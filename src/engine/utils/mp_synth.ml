(** MT-32 (Munt) and OPL2 (Nuked-OPL3) synthesizer backends for Mp_seq. *)

module Mt32 = struct
  type t = {
    ctx : Mt32emu.t;
    sysex_init : string list;
    mutable active_notes : int array;
  }

  let send_init ctx sysex_init =
    List.iter (fun s -> Mt32emu.play_sysex ctx s) sysex_init

  let create ~control_rom ~pcm_rom ~sysex_init () =
    let ctx = Mt32emu.create ~samplerate:48000.0 () in
    match Mt32emu.add_rom_file ctx control_rom with
    | Error e -> Error e
    | Ok () -> (
        match Mt32emu.add_rom_file ctx pcm_rom with
        | Error e -> Error e
        | Ok () -> (
            match Mt32emu.open_synth ctx with
            | Error e -> Error e
            | Ok () ->
                send_init ctx sysex_init;
                Ok { ctx; sysex_init; active_notes = Array.make 8 (-1) }))

  let midi_msg ctx status d1 d2 =
    let m =
      Int32.(
        logor
          (of_int (status land 0xFF))
          (logor
             (shift_left (of_int (d1 land 0x7F)) 8)
             (shift_left (of_int (d2 land 0x7F)) 16)))
    in
    Mt32emu.play_msg ctx m

  let ch_of_voice voice = (voice + 1) land 0x0F

  let reset t =
    for ch = 0 to 15 do
      midi_msg t.ctx (0xB0 lor ch) 0x7B 0
    done;
    Array.fill t.active_notes 0 8 (-1)

  let notes_off t ~voice =
    let ch = ch_of_voice voice in
    midi_msg t.ctx (0xB0 lor ch) 0x7B 0;
    t.active_notes.(voice) <- -1

  let note_on t ~voice ~note ~vel =
    let ch = ch_of_voice voice in
    if t.active_notes.(voice) >= 0 then
      midi_msg t.ctx (0x80 lor ch) t.active_notes.(voice) 0;
    midi_msg t.ctx (0x90 lor ch) note vel;
    t.active_notes.(voice) <- note

  let program_change t ~voice ~program =
    let ch = ch_of_voice voice in
    let msg = Int32.(logor (of_int (0xC0 lor ch)) (shift_left (of_int (program land 0x7F)) 8)) in
    Mt32emu.play_msg t.ctx msg

  let set_volume t ~voice ~volume =
    let ch = ch_of_voice voice in
    midi_msg t.ctx (0xB0 lor ch) 0x07 volume

  let set_bend t ~voice ~bend =
    let ch = ch_of_voice voice in
    let val14 = max 0 (min 16383 (8192 + bend * 64)) in
    midi_msg t.ctx (0xE0 lor ch) (val14 land 0x7F) ((val14 lsr 7) land 0x7F)

  let set_pan t ~voice ~pan =
    let ch = ch_of_voice voice in
    midi_msg t.ctx (0xB0 lor ch) 0x0A pan

  let render t buf ~num_samples =
    Mt32emu.render_bit16s t.ctx buf ~num_samples ()
end

module Opl2 = struct
  type t = {
    chip : Nuked_opl3.t;
    data : string;
    patches_off : int;
    shadow : int array;
    fnums : int array;
  }

  let mod_ops = [| 0x00; 0x01; 0x02; 0x08; 0x09; 0x0A; 0x10; 0x11; 0x12 |]
  let car_ops = [| 0x03; 0x04; 0x05; 0x0B; 0x0C; 0x0D; 0x13; 0x14; 0x15 |]

  let fnum_table =
    [| 0x200; 0x21E; 0x23F; 0x261; 0x285; 0x2AB; 0x2D4; 0x2FF; 0x32D; 0x35D; 0x390; 0x3C7 |]

  let write t reg v =
    let v = v land 0xFF in
    t.shadow.(reg land 0xFF) <- v;
    Nuked_opl3.write_reg t.chip reg v

  let reset t =
    Nuked_opl3.reset t.chip ~samplerate:48000 ();
    Array.fill t.shadow 0 256 0;
    write t 0x01 0x20;
    for ch = 0 to 8 do
      write t (0xB0 + ch) 0
    done

  let create ~driver () =
    let chip = Nuked_opl3.create ~samplerate:48000 () in
    let t =
      {
        chip;
        data = driver.Mp_driver.data;
        patches_off = driver.Mp_driver.opl_patches_off;
        shadow = Array.make 256 0;
        fnums = Array.make 9 0;
      }
    in
    reset t;
    t

  let u8 s i =
    if i >= 0 && i < String.length s then Char.code (String.get s i) else 0

  let load_operator t op off =
    let b k = u8 t.data (off + k) in
    let am = if b 11 <> 0 then 0x80 else 0 in
    let vib = if b 12 <> 0 then 0x40 else 0 in
    let egt = if b 4 <> 0 then 0x20 else 0 in
    let ksr = if b 5 <> 0 then 0x10 else 0 in
    let mult = b 9 land 0x0F in
    write t (0x20 + op) (am lor vib lor egt lor ksr lor mult);
    let tl = 0x3F - (b 6 land 0x3F) in
    let ksl = (b 7 land 0x03) lsl 6 in
    write t (0x40 + op) (tl lor ksl);
    write t (0x60 + op) (((b 0 land 0x0F) lsl 4) lor (b 1 land 0x0F));
    write t (0x80 + op) (((b 2 land 0x0F) lsl 4) lor (b 3 land 0x0F));
    write t (0xE0 + op) (b 8 land 0x03)

  let program_change t ~voice ~program =
    if voice >= 0 && voice < 9 then begin
      let off = t.patches_off + program * 44 in
      if off + 44 <= String.length t.data then begin
        load_operator t mod_ops.(voice) off;
        load_operator t car_ops.(voice) (off + 22);
        let fb = (u8 t.data (off + 10) land 0x07) lsl 1 in
        let conn = if u8 t.data (off + 13) = 0 then 1 else 0 in
        write t (0xC0 + voice) (fb lor conn)
      end
    end

  let set_volume t ~voice ~volume =
    if voice >= 0 && voice < 9 then begin
      let reg = 0x40 + car_ops.(voice) in
      let ksl = t.shadow.(reg) land 0xC0 in
      let tl = 0x3F - max 0 (min 63 volume) in
      write t reg (ksl lor tl)
    end

  let notes_off t ~voice =
    if voice >= 0 && voice < 9 then begin
      let reg = 0xB0 + voice in
      write t reg (t.shadow.(reg) land 0xDF);
      (* Advance one chip cycle so Nuked-OPL3 latches key-off even if note_on follows immediately *)
      ignore (Nuked_opl3.generate t.chip)
    end

  let note_on t ~voice ~note ~vel =
    if voice >= 0 && voice < 9 && note > 0 then begin
      notes_off t ~voice;
      let semi = note mod 12 in
      let oct = max 0 (min 7 (note / 12)) in
      let fnum = fnum_table.(semi) in
      t.fnums.(voice) <- fnum;
      write t (0xA0 + voice) (fnum land 0xFF);
      write t (0xB0 + voice) (0x20 lor (oct lsl 2) lor ((fnum lsr 8) land 0x03));
      set_volume t ~voice ~volume:(max 0 (min 63 vel))
    end

  let set_bend t ~voice ~bend =
    if voice >= 0 && voice < 9 then begin
      let b_reg = 0xB0 + voice in
      let a_reg = 0xA0 + voice in
      let cur = ((t.shadow.(b_reg) land 0x1F) lsl 8) lor t.shadow.(a_reg) in
      let next = (cur + bend) land 0x1FFF in
      write t a_reg (next land 0xFF);
      write t b_reg ((t.shadow.(b_reg) land 0x20) lor ((next lsr 8) land 0x1F))
    end

  let set_pan _t ~voice:_ ~pan:_ = ()

  let render t buf ~num_samples =
    Nuked_opl3.generate_stream t.chip buf ~num_samples ()
end
