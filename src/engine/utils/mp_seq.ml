(** Pure OCaml ~60 Hz MicroProse sound & music sequencer. *)

module type SYNTH = sig
  type t
  val reset : t -> unit
  val note_on : t -> voice:int -> note:int -> vel:int -> unit
  val notes_off : t -> voice:int -> unit
  val program_change : t -> voice:int -> program:int -> unit
  val set_volume : t -> voice:int -> volume:int -> unit
  val set_bend : t -> voice:int -> bend:int -> unit
  val set_pan : t -> voice:int -> pan:int -> unit
end

module Make (S : SYNTH) = struct
  type voice_state = {
    mutable delay : int;
    mutable bend_step : int;
    mutable vol_step : int;
    mutable pan_step : int;
    mutable note : int;
    mutable program : int;
    mutable velocity : int;
    mutable staccato : int;
    mutable off_timer : int;
    mutable vol_timer : int;
    mutable bend_timer : int;
    mutable pan_timer : int;
    mutable volume : int;
    mutable bend : int;
    mutable pan : int;
    mutable vol_period : int;
    mutable bend_period : int;
    mutable pan_period : int;
    mutable bend_count : int;
    mutable loop_start : int;
    mutable pc : int;
    mutable loop1_pc : int;
    mutable loop2_pc : int;
    mutable loop1_cnt : int;
    mutable loop2_cnt : int;
    mutable next_seq : int;
    mutable last_notes : int array;
  }

  let make_voice () =
    {
      delay = 0;
      bend_step = 0;
      vol_step = 0;
      pan_step = 0;
      note = 0;
      program = 0;
      velocity = 64;
      staccato = 0;
      off_timer = 0;
      vol_timer = 0;
      bend_timer = 0;
      pan_timer = 0;
      volume = 63;
      bend = 0;
      pan = 0x40;
      vol_period = 0;
      bend_period = 0;
      pan_period = 0;
      bend_count = 0;
      loop_start = 0;
      pc = 0;
      loop1_pc = 0;
      loop2_pc = 0;
      loop1_cnt = 0;
      loop2_cnt = 0;
      next_seq = 0;
      last_notes = [| 0xFF; 0xFF; 0xFF; 0xFF |];
    }

  type t = {
    driver : Mp_driver.t;
    synth : S.t;
    voices : voice_state array;
    mutable rotate_idx : int array;
    mutable active : bool;
  }

  let create driver synth =
    let voices = Array.init 8 (fun _ -> make_voice ()) in
    let rotate_idx = Array.make (Array.length driver.Mp_driver.fx_table) 0 in
    { driver; synth; voices; rotate_idx; active = false }

  let u8 data i =
    if i >= 0 && i < String.length data then Char.code (String.get data i)
    else 0

  let s8 data i =
    let v = u8 data i in
    if v >= 128 then v - 256 else v

  let start_voice t ~voice_idx ~seq_off =
    let v = t.voices.(voice_idx) in
    v.delay <- 1;
    v.bend_step <- 0;
    v.vol_step <- 0;
    v.pan_step <- 0;
    v.off_timer <- 0;
    v.vol_timer <- 0;
    v.bend_timer <- 0;
    v.pan_timer <- 0;
    v.loop_start <- seq_off;
    v.pc <- seq_off;
    v.loop1_pc <- seq_off;
    v.loop2_pc <- seq_off;
    v.loop1_cnt <- 0;
    v.loop2_cnt <- 0;
    v.next_seq <- 0;
    v.last_notes <- [| 0xFF; 0xFF; 0xFF; 0xFF |];
    t.active <- true

  let stop_all t =
    Array.iteri
      (fun i v ->
        v.delay <- 0;
        S.notes_off t.synth ~voice:i)
      t.voices;
    S.reset t.synth;
    t.active <- false

  let rec run_fx t fx_idx = function
    | Mp_driver.Stop -> stop_all t
    | Mp_driver.Voices vs ->
        List.iter
          (fun { Mp_driver.voice; seq_off } ->
            start_voice t ~voice_idx:voice ~seq_off)
          vs
    | Mp_driver.Rotate branches ->
        let n = List.length branches in
        if n > 0 then begin
          let idx = t.rotate_idx.(fx_idx) mod n in
          t.rotate_idx.(fx_idx) <- (idx + 1) mod n;
          run_fx t fx_idx (List.nth branches idx)
        end

  let play_fx_id t n =
    let tbl = t.driver.Mp_driver.fx_table in
    if n >= 0 && n < Array.length tbl then run_fx t n tbl.(n)

  let play_fx t fx = play_fx_id t (Mp_driver.fx_to_int fx)

  let voice_tick t voice_idx =
    let v = t.voices.(voice_idx) in
    let data = t.driver.Mp_driver.data in
    if v.delay = 0 then ()
    else begin
      if v.off_timer > 0 then begin
        v.off_timer <- v.off_timer - 1;
        if v.off_timer = 0 then S.notes_off t.synth ~voice:voice_idx
      end;
      v.delay <- v.delay - 1;
      if v.delay <= 0 then begin
        let chord_played = ref false in
        let rec parse_cmds () =
          if v.pc < 0 || v.pc >= String.length data then v.delay <- 0
          else
            let op = u8 data v.pc in
            if op <= 0xF1 then ()
            else begin
              (match op with
              | 0xFF ->
                  if v.loop1_cnt = 0 then begin
                    let cnt = u8 data (v.pc + 1) in
                    if cnt = 0 then begin
                      v.pc <- v.pc + 2;
                      v.loop1_pc <- v.pc;
                      v.loop1_cnt <- 0
                    end else begin
                      v.loop1_cnt <- cnt;
                      v.pc <- v.loop1_pc
                    end
                  end else begin
                    v.loop1_cnt <- v.loop1_cnt - 1;
                    if v.loop1_cnt = 0 then begin
                      v.pc <- v.pc + 2;
                      v.loop1_pc <- v.pc
                    end else v.pc <- v.loop1_pc
                  end
              | 0xFE ->
                  if v.loop2_cnt = 0 then begin
                    let cnt = u8 data (v.pc + 1) in
                    if cnt = 0 then begin
                      v.pc <- v.pc + 2;
                      v.loop2_pc <- v.pc;
                      v.loop1_cnt <- 0;
                      v.loop2_cnt <- 0
                    end else begin
                      v.loop2_cnt <- cnt;
                      v.pc <- v.loop2_pc
                    end
                  end else begin
                    v.loop2_cnt <- v.loop2_cnt - 1;
                    if v.loop2_cnt = 0 then begin
                      v.pc <- v.pc + 2;
                      v.loop2_pc <- v.pc;
                      v.loop1_pc <- v.pc
                    end else v.pc <- v.loop2_pc
                  end
              | 0xFD ->
                  if v.next_seq = 0 then v.pc <- v.loop_start
                  else begin
                    v.loop_start <- v.next_seq;
                    v.pc <- v.next_seq;
                    v.loop1_pc <- v.next_seq;
                    v.loop2_pc <- v.next_seq
                  end
              | 0xFC ->
                  let prog = u8 data (v.pc + 1) in
                  v.program <- prog;
                  v.pc <- v.pc + 2;
                  S.program_change t.synth ~voice:voice_idx ~program:prog
              | 0xFB ->
                  v.staccato <- s8 data (v.pc + 1);
                  v.pc <- v.pc + 2
              | 0xFA ->
                  v.bend_period <- u8 data (v.pc + 1);
                  v.bend_step <- s8 data (v.pc + 2);
                  v.bend_count <- u8 data (v.pc + 3);
                  v.bend_timer <- 1;
                  v.pc <- v.pc + 4
              | 0xF9 ->
                  v.velocity <- u8 data (v.pc + 1);
                  v.pc <- v.pc + 2
              | 0xF8 ->
                  v.vol_period <- u8 data (v.pc + 1);
                  v.vol_step <- s8 data (v.pc + 2);
                  v.vol_timer <- 1;
                  v.pc <- v.pc + 3
              | 0xF7 ->
                  let b = s8 data (v.pc + 1) in
                  v.bend <- b;
                  v.pc <- v.pc + 2;
                  S.set_bend t.synth ~voice:voice_idx ~bend:b
              | 0xF6 ->
                  let vol = u8 data (v.pc + 1) in
                  v.volume <- vol;
                  v.pc <- v.pc + 2;
                  S.set_volume t.synth ~voice:voice_idx ~volume:vol
              | 0xF5 ->
                  let n = u8 data (v.pc + 1) in
                  for k = 0 to min 3 (n - 1) do
                    let note = u8 data (v.pc + 2 + k) in
                    v.last_notes.(k) <- note;
                    S.note_on t.synth ~voice:voice_idx ~note ~vel:v.velocity
                  done;
                  for k = n to 3 do
                    v.last_notes.(k) <- 0xFF
                  done;
                  let dur = u8 data (v.pc + 2 + n) in
                  v.delay <- dur;
                  v.off_timer <- max 0 (dur - v.staccato);
                  v.pc <- v.pc + n + 3;
                  chord_played := true
              | 0xF4 ->
                  let p = u8 data (v.pc + 1) in
                  v.pan <- p;
                  v.pc <- v.pc + 2;
                  S.set_pan t.synth ~voice:voice_idx ~pan:p
              | 0xF3 ->
                  v.pan_period <- u8 data (v.pc + 1);
                  v.pan_step <- s8 data (v.pc + 2);
                  if v.pan_step = 0 then S.set_pan t.synth ~voice:voice_idx ~pan:0x40;
                  v.pan_timer <- 1;
                  v.pc <- v.pc + 3
              | 0xF2 ->
                  let n = u8 data (v.pc + 1) in
                  v.pc <- v.pc + n + 3
              | _ -> v.pc <- v.pc + 1);
              if not !chord_played && v.pc <> 0 then parse_cmds ()
            end
        in
        parse_cmds ();
        if not !chord_played && v.pc > 0 && v.pc + 1 < String.length data then begin
          let note = u8 data v.pc in
          let dur = u8 data (v.pc + 1) in
          v.note <- note;
          v.delay <- dur;
          v.pc <- v.pc + 2;
          if note = 0 || dur = 0 then S.notes_off t.synth ~voice:voice_idx
          else begin
            v.off_timer <- max 0 (dur - v.staccato);
            if not (v.staccato < 0 && v.last_notes.(0) = note) then
              S.note_on t.synth ~voice:voice_idx ~note ~vel:v.velocity;
            v.last_notes.(0) <- note
          end
        end
      end;

      (* Envelopes *)
      if v.vol_step <> 0 then begin
        v.vol_timer <- v.vol_timer - 1;
        if v.vol_timer <= 0 then begin
          v.vol_timer <- max 1 v.vol_period;
          v.volume <- max 0 (min 127 (v.volume + v.vol_step));
          S.set_volume t.synth ~voice:voice_idx ~volume:v.volume
        end
      end;
      if v.bend_step <> 0 then begin
        v.bend_timer <- v.bend_timer - 1;
        if v.bend_timer <= 0 then begin
          v.bend_timer <- max 1 v.bend_period;
          v.bend <- v.bend + v.bend_step;
          S.set_bend t.synth ~voice:voice_idx ~bend:v.bend
        end;
        v.bend_count <- v.bend_count - 1;
        if v.bend_count <= 0 then v.bend_step <- 0
      end;
      if v.pan_step <> 0 then begin
        v.pan_timer <- v.pan_timer - 1;
        if v.pan_timer <= 0 then begin
          v.pan_timer <- max 1 v.pan_period;
          v.pan <- max 0 (min 127 (v.pan + v.pan_step));
          S.set_pan t.synth ~voice:voice_idx ~pan:v.pan
        end
      end
    end

  let tick t =
    if t.active then
      for i = 0 to 7 do
        voice_tick t i
      done
end
