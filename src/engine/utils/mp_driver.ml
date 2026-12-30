open Containers

(** Named sound/music entries corresponding to the Railroad Tycoon
    ASOUND.RR / RSOUND.RR jump table (indices 0..22). *)
type fx =
  | Stop_all                (* 0 *)
  | Stop_music              (* 1: sets next_seq = 0x0000 to stop cleanly *)
  | Title_theme             (* 2 *)
  | Train_whistle_fanfare   (* 3: 4-way rotating whistle/chug *)
  | Crossing_bell           (* 4 *)
  | Delivery_bell_very_low  (* 5 *)
  | Delivery_bell_low       (* 6 *)
  | Delivery_bell_mid       (* 7 *)
  | Fiscal_end_main         (* 8 *)
  | Alarm_bell              (* 9 *)
  | Track_build             (* 10 *)
  | Track_remove            (* 11 *)
  | Delivery_bell_high      (* 12 *)
  | Train_woosh             (* 13: pitch-shifted puff/woosh *)
  | Station_build           (* 14 *)
  | Train_chug_seq          (* 15: multi-note horn/chug sequence *)
  | Stock_ticker            (* 16 *)
  | Short_chime             (* 17 *)
  | Alt_song                (* 18 *)
  | Fiscal_end_short        (* 19: 4-way rotating short end-period songs *)
  | Long_alarm              (* 20 *)
  | Train_horn_long         (* 21 *)
  | Train_horn_short        (* 22 *)

let fx_to_int = function
  | Stop_all -> 0
  | Stop_music -> 1
  | Title_theme -> 2
  | Train_whistle_fanfare -> 3
  | Crossing_bell -> 4
  | Delivery_bell_very_low -> 5
  | Delivery_bell_low -> 6
  | Delivery_bell_mid -> 7
  | Fiscal_end_main -> 8
  | Alarm_bell -> 9
  | Track_build -> 10
  | Track_remove -> 11
  | Delivery_bell_high -> 12
  | Train_woosh -> 13
  | Station_build -> 14
  | Train_chug_seq -> 15
  | Stock_ticker -> 16
  | Short_chime -> 17
  | Alt_song -> 18
  | Fiscal_end_short -> 19
  | Long_alarm -> 20
  | Train_horn_long -> 21
  | Train_horn_short -> 22

let fx_of_int = function
  | 0 -> Some Stop_all
  | 1 -> Some Stop_music
  | 2 -> Some Title_theme
  | 3 -> Some Train_whistle_fanfare
  | 4 -> Some Crossing_bell
  | 5 -> Some Delivery_bell_very_low
  | 6 -> Some Delivery_bell_low
  | 7 -> Some Delivery_bell_mid
  | 8 -> Some Fiscal_end_main
  | 9 -> Some Alarm_bell
  | 10 -> Some Track_build
  | 11 -> Some Track_remove
  | 12 -> Some Delivery_bell_high
  | 13 -> Some Train_woosh
  | 14 -> Some Station_build
  | 15 -> Some Train_chug_seq
  | 16 -> Some Stock_ticker
  | 17 -> Some Short_chime
  | 18 -> Some Alt_song
  | 19 -> Some Fiscal_end_short
  | 20 -> Some Long_alarm
  | 21 -> Some Train_horn_long
  | 22 -> Some Train_horn_short
  | _ -> None

let fx_to_string = function
  | Stop_all -> "Stop_all"
  | Stop_music -> "Stop_music"
  | Title_theme -> "Title_theme"
  | Train_whistle_fanfare -> "Train_whistle_fanfare"
  | Crossing_bell -> "Crossing_bell"
  | Delivery_bell_very_low -> "Delivery_bell_very_low"
  | Delivery_bell_low -> "Delivery_bell_low"
  | Delivery_bell_mid -> "Delivery_bell_mid"
  | Fiscal_end_main -> "Fiscal_end_main"
  | Alarm_bell -> "Alarm_bell"
  | Track_build -> "Track_build"
  | Track_remove -> "Track_remove"
  | Delivery_bell_high -> "Delivery_bell_high"
  | Train_woosh -> "Train_woosh"
  | Station_build -> "Station_build"
  | Train_chug_seq -> "Train_chug_seq"
  | Stock_ticker -> "Stock_ticker"
  | Short_chime -> "Short_chime"
  | Alt_song -> "Alt_song"
  | Fiscal_end_short -> "Fiscal_end_short"
  | Long_alarm -> "Long_alarm"
  | Train_horn_long -> "Train_horn_long"
  | Train_horn_short -> "Train_horn_short"

type voice_seq = {
  voice : int;
  seq_off : int;
}

type fx_action =
  | Stop
  | Voices of voice_seq list
  | Rotate of fx_action list

type t = {
  code : string;
  data : string;
  fx_table : fx_action array;
  sysex_init : string list;
  opl_patches_off : int;
}

let u8 s i = Char.code (String.get s i)
let u16 s i = u8 s i lor (u8 s (i + 1) lsl 8)
let s8 s i = let v = u8 s i in if v >= 128 then v - 256 else v

let read_file_string path =
  let ic = open_in_bin path in
  let len = in_channel_length ic in
  let buf = Bytes.create len in
  really_input ic buf 0 len;
  close_in ic;
  Bytes.to_string buf

let find_fx_table code =
  let len = String.length code in
  let rec loop i =
    if i + 17 > len then failwith "Mp_driver: fx_table not found"
    else if
      u8 code i = 0x83
      && u8 code (i + 1) = 0xFB
      && u8 code (i + 3) = 0x7F
      && u8 code (i + 5) = 0x1E
      && u8 code (i + 6) = 0xB8
      && u8 code (i + 9) = 0x8E
      && u8 code (i + 10) = 0xD8
      && u8 code (i + 11) = 0xD1
      && u8 code (i + 12) = 0xE3
      && u8 code (i + 13) = 0x2E
      && u8 code (i + 14) = 0xFF
      && u8 code (i + 15) = 0x97
    then
      let max_fx = u8 code (i + 2) in
      let table_off = u16 code (i + 16) in
      (max_fx, table_off)
    else loop (i + 1)
  in
  loop 0

let extract_voice_seq_pairs code start_off max_len =
  let limit = min (String.length code) (start_off + max_len) in
  let rec loop i acc =
    if i + 1 > limit then List.rev acc
    else
      let b0 = u8 code i in
      (* Stop if we hit retf (0xCB), ret (0xC3), or jmp near (0xE9) after pairs *)
      if (b0 = 0xCB || b0 = 0xC3 || b0 = 0xE9) && not (List.is_empty acc) then List.rev acc
      (* Pair: lea bx, [voice]; lea cx, [seq] *)
      else if i + 8 <= limit && b0 = 0x8D && u8 code (i + 1) = 0x1E && u8 code (i + 4) = 0x8D && u8 code (i + 5) = 0x0E then
        let voice_off = u16 code (i + 2) in
        let seq_off = u16 code (i + 6) in
        let next_i = i + 8 in
        let next_i =
          if next_i + 3 <= limit && u8 code next_i = 0xE8 then next_i + 3
          else next_i
        in
        loop next_i ((voice_off, seq_off) :: acc)
      (* Conditional pair (e.g. ASOUND.RR fx[3]): lea bx, [voice]; cmp byte [bx], 0; jne +7; lea cx, [seq] *)
      else if
        i + 13 <= limit
        && b0 = 0x8D && u8 code (i + 1) = 0x1E
        && u8 code (i + 4) = 0x80 && u8 code (i + 5) = 0x3F && u8 code (i + 6) = 0x00
        && u8 code (i + 7) = 0x75 && u8 code (i + 8) = 0x07
        && u8 code (i + 9) = 0x8D && u8 code (i + 10) = 0x0E
      then
        let voice_off = u16 code (i + 2) in
        let seq_off = u16 code (i + 11) in
        let next_i = i + 13 in
        let next_i =
          if next_i + 3 <= limit && u8 code next_i = 0xE8 then next_i + 3
          else next_i
        in
        loop next_i ((voice_off, seq_off) :: acc)
      else if b0 = 0xE8 && i + 3 <= limit then
        loop (i + 3) acc
      else
        loop (i + 1) acc
  in
  loop start_off []

let extract_sysex_init code data =
  (* Find Roland SysEx header 41 10 16 12 in data *)
  let dlen = String.length data in
  let rec find_hdr i =
    if i + 4 > dlen then None
    else if
      u8 data i = 0x41
      && u8 data (i + 1) = 0x10
      && u8 data (i + 2) = 0x16
      && u8 data (i + 3) = 0x12
    then Some i
    else find_hdr (i + 1)
  in
  match find_hdr 0 with
  | None -> []
  | Some _ ->
      (* Find all `8D 06 <imm16> E8` calls to send_sysex in start_music *)
      let clen = String.length code in
      let rec scan i acc =
        if i + 7 > clen then List.rev acc
        else if u8 code i = 0x8D && u8 code (i + 1) = 0x06 && u8 code (i + 4) = 0xE8 then
          let off = u16 code (i + 2) in
          if off < dlen then
            (* Read 0xFF-terminated payload and wrap in F0 41 10 16 12 ... csum F7 *)
            let rec read_payload j bytes =
              if j >= dlen || u8 data j = 0xFF then List.rev bytes
              else read_payload (j + 1) (u8 data j :: bytes)
            in
            let payload = read_payload off [] in
            if List.length payload >= 3 then
              let sum = List.fold_left ( + ) 0 payload in
              let csum = (128 - (sum mod 128)) land 0x7F in
              let full = [ 0xF0; 0x41; 0x10; 0x16; 0x12 ] @ payload @ [ csum; 0xF7 ] in
              let s = String.init (List.length full) (fun idx -> Char.chr (List.nth full idx)) in
              scan (i + 7) (s :: acc)
            else scan (i + 1) acc
          else scan (i + 1) acc
        else scan (i + 1) acc
      in
      scan 0 []

let load path =
  let raw = read_file_string path in
  let e_cparhdr = u16 raw 8 in
  let hdr = e_cparhdr * 16 in
  let _cseg, dseg, _dsize = (u16 raw (hdr + 40), u16 raw (hdr + 42), u16 raw (hdr + 44)) in
  let code_len = dseg * 16 in
  let code = String.sub raw hdr code_len in
  let data = String.sub raw (hdr + code_len) (String.length raw - hdr - code_len) in
  let max_fx, table_off = find_fx_table code in
  let raw_ptrs = Array.init (max_fx + 1) (fun i -> u16 code (table_off + i * 2)) in

  (* Collect all voice/seq pairs per fx handler *)
  let raw_pairs = Array.map (fun p -> extract_voice_seq_pairs code p 96) raw_ptrs in

  (* Determine base voice offset and struct stride (0x18 for ASOUND.RR, 0x1E for RSOUND.RR) *)
  let voice_offs =
    Array.fold_left
      (fun acc pairs ->
        List.fold_left (fun a (v, _) -> v :: a) acc pairs)
      [] raw_pairs
    |> List.sort_uniq ~cmp:Int.compare
  in
  let base_voice = match voice_offs with v :: _ -> v | [] -> max_int in
  let voice_stride =
    let rec min_diff best = function
      | a :: (b :: _ as rest) ->
          let d = b - a in
          min_diff (if d > 0 && d < best then d else best) rest
      | _ -> best
    in
    let d = min_diff max_int voice_offs in
    if d < max_int then d else 0x1E
  in
  let to_voice_seq (v, seq_off) =
    let voice = if base_voice < max_int then (v - base_voice) / voice_stride else 0 in
    { voice = max 0 (min 7 voice); seq_off }
  in

  let is_next_seq_handler p =
    let limit = min (String.length code - 3) (p + 20) in
    let rec scan i =
      if i >= limit then false
      else if u8 code i = 0x89 && u8 code (i + 1) = 0x4F && (u8 code (i + 2) = 0x0C || u8 code (i + 2) = 0x12) then
        true
      else scan (i + 1)
    in
    scan p
  in

  let fx_table =
    Array.mapi
      (fun i p ->
        if i = 0 || is_next_seq_handler p then Stop
        else
          (* Check for 4-way rotating jump table: 2E 8B 1E .. .. 83 E3 0E 2E FF A7 <tbl> *)
          let is_jump_tbl =
            p + 13 <= String.length code
            && u8 code p = 0x2E
            && u8 code (p + 1) = 0x8B
            && u8 code (p + 2) = 0x1E
            && u8 code (p + 5) = 0x83
            && u8 code (p + 6) = 0xE3
            && u8 code (p + 8) = 0x2E
            && u8 code (p + 9) = 0xFF
            && u8 code (p + 10) = 0xA7
          in
          if is_jump_tbl then
            let tbl_off = u16 code (p + 11) in
            let branches =
              List.init 4 (fun k ->
                  let target = u16 code (tbl_off + k * 2) in
                  let pairs = extract_voice_seq_pairs code target 48 in
                  Voices (List.map to_voice_seq pairs))
            in
            Rotate branches
          else
            let pairs = raw_pairs.(i) in
            if List.length pairs >= 2 && u8 code p = 0x2E && u8 code (p + 1) = 0x8A then
              (* Group consecutive (voice, seq) pairs into separate rotating songs *)
              let groups =
                let rec split cur prev_v acc = function
                  | [] -> List.rev (List.rev cur :: acc)
                  | ({ voice; _ } as vs) :: rest ->
                      if not (List.is_empty cur) && voice <= prev_v then
                        split [ vs ] voice (List.rev cur :: acc) rest
                      else
                        split (vs :: cur) voice acc rest
                in
                split [] (-1) [] (List.map to_voice_seq pairs)
              in
              Rotate (List.map (fun g -> Voices g) groups)
            else
              Voices (List.map to_voice_seq pairs))
      raw_ptrs
  in

  let sysex_init = extract_sysex_init code data in
  { code; data; fx_table; sysex_init; opl_patches_off = 0x50 }
