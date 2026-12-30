open! Containers
open Tsdl
open Tsdl_mixer

module StringMap = Utils.StringMap
module Mt32_seq = Mp_seq.Make (Mp_synth.Mt32)
module Opl2_seq = Mp_seq.Make (Mp_synth.Opl2)

type backend =
  | Auto
  | Mt32
  | Opl2
  | Ogg

type sound_queue = {
  sound: string;
  time: int option;
  loop: int;
}

type synth_engine =
  | No_synth
  | Synth_mt32 of {
      dev: Sdl.audio_device_id;
      seq: Mt32_seq.t;
      synth: Mp_synth.Mt32.t;
      buf: (int, Bigarray.int16_signed_elt, Bigarray.c_layout) Bigarray.Array1.t;
    }
  | Synth_opl2 of {
      dev: Sdl.audio_device_id;
      seq: Opl2_seq.t;
      synth: Mp_synth.Opl2.t;
      buf: (int, Bigarray.int16_signed_elt, Bigarray.c_layout) Bigarray.Array1.t;
    }

type t = {
  enabled: bool;
  sounds: Mixer.chunk StringMap.t;
  mutable to_play: sound_queue list;
  music: Mixer.music StringMap.t;
  synth_engine: synth_engine;
}

let default = {
  enabled=false;
  sounds=StringMap.empty;
  to_play=[];
  music=StringMap.empty;
  synth_engine=No_synth;
}

let is_synth v =
  match v.synth_engine with
  | No_synth -> false
  | Synth_mt32 _ | Synth_opl2 _ -> true

let samples_per_tick = 800 (* 48000 Hz / 60 Hz *)

let open_sdl_synth_device () =
  let spec = Sdl.{
    as_freq = 48000;
    as_format = Audio.s16_sys;
    as_channels = 2;
    as_silence = 0;
    as_samples = 255;
    as_size = 0l;
    as_callback = None;
  } in
  match Sdl.open_audio_device None false spec 0 with
  | Ok (dev, _) ->
      Sdl.pause_audio_device dev false;
      Some dev
  | Error (`Msg e) ->
      Printf.eprintf "Warning: Failed to open SDL audio device: %s\n%!" e;
      None

let find_mt32_roms () =
  let candidates = [
    ("MT32_CONTROL.ROM", "MT32_PCM.ROM");
    ("CM32L_CONTROL.ROM", "CM32L_PCM.ROM");
  ] in
  let rom_dir_opt = Paths.get_env_opt "RAILS_ROM_DIR" in
  let find_file name =
    let p0 = Option.map (fun d -> Filename.concat d name) rom_dir_opt in
    match p0 with
    | Some p when Sys.file_exists p -> Some p
    | _ ->
        let p1 = Paths.resolve_data_path name in
        if Sys.file_exists p1 then Some p1
        else
          let p2 = Filename.concat (Paths.find_asset_dir "roms") name in
          if Sys.file_exists p2 then Some p2 else None
  in
  List.find_map
    (fun (ctrl, pcm) ->
      match find_file ctrl, find_file pcm with
      | Some c, Some p -> Some (c, p)
      | _ -> None)
    candidates

let try_init_mt32 () =
  let rsound = Paths.resolve_data_path "RSOUND.RR" in
  if not (Sys.file_exists rsound) then None
  else
    match find_mt32_roms () with
    | None -> None
    | Some (control_rom, pcm_rom) -> (
        try
          let driver = Mp_driver.load rsound in
          match
            Mp_synth.Mt32.create ~control_rom ~pcm_rom
              ~sysex_init:driver.Mp_driver.sysex_init ()
          with
          | Error e ->
              Printf.eprintf "Warning: MT-32 init failed: %s\n%!" e;
              None
          | Ok synth -> (
              match open_sdl_synth_device () with
              | None -> None
              | Some dev ->
                  let seq = Mt32_seq.create driver synth in
                  let buf =
                    Bigarray.Array1.create Bigarray.int16_signed
                      Bigarray.c_layout (samples_per_tick * 2)
                  in
                  Printf.printf "Audio backend: MT-32 (Munt)\n%!";
                  Some (Synth_mt32 { dev; seq; synth; buf }))
        with exn ->
          Printf.eprintf "Warning: Failed to load RSOUND.RR: %s\n%!"
            (Printexc.to_string exn);
          None)

let try_init_opl2 () =
  let asound = Paths.resolve_data_path "ASOUND.RR" in
  if not (Sys.file_exists asound) then None
  else
    try
      let driver = Mp_driver.load asound in
      let synth = Mp_synth.Opl2.create ~driver () in
      match open_sdl_synth_device () with
      | None -> None
      | Some dev ->
          let seq = Opl2_seq.create driver synth in
          let buf =
            Bigarray.Array1.create Bigarray.int16_signed Bigarray.c_layout
              (samples_per_tick * 2)
          in
          Printf.printf "Audio backend: OPL2 (Nuked-OPL3)\n%!";
          Some (Synth_opl2 { dev; seq; synth; buf })
    with exn ->
      Printf.eprintf "Warning: Failed to load ASOUND.RR: %s\n%!"
        (Printexc.to_string exn);
      None

let init ?(backend = Auto) () =
  print_endline "Init audio...";
  Sdl.init Sdl.Init.audio |> ignore;
  let synth_engine =
    match backend with
    | Ogg -> No_synth
    | Mt32 -> (
        match try_init_mt32 () with
        | Some s -> s
        | None -> (
            match try_init_opl2 () with
            | Some s -> s
            | None -> No_synth))
    | Opl2 -> (
        match try_init_opl2 () with
        | Some s -> s
        | None -> No_synth)
    | Auto -> (
        match try_init_mt32 () with
        | Some s -> s
        | None -> (
            match try_init_opl2 () with
            | Some s -> s
            | None -> No_synth))
  in
  match synth_engine with
  | Synth_mt32 _ | Synth_opl2 _ ->
      {
        enabled=true;
        sounds=StringMap.empty;
        to_play=[];
        music=StringMap.empty;
        synth_engine;
      }
  | No_synth ->
      Mixer.open_audio 48000 Mixer.default_format 2 1024 |> ignore;
      let get_files_of_dir dirname =
        let real_dir = Paths.find_asset_dir dirname in
        if not (Sys.file_exists real_dir && Sys.is_directory real_dir) then []
        else
          let files = Utils.files_of_dir real_dir in
          List.filter (fun file ->
          String.equal (Filename.extension file) ".ogg") files
      in
      let sound_files = get_files_of_dir "sound" in
      let sounds =
        List.fold_left (fun acc file ->
          let sound = Mixer.load_wav file |> Result.get_exn in
          let sound_name = Filename.basename file
            |> Filename.chop_extension
          in
          StringMap.add sound_name sound acc)
        StringMap.empty
        sound_files
      in
      let music_files = get_files_of_dir "music" in
      let music =
        List.fold_left (fun acc file ->
          let music = Mixer.load_mus file |> Result.get_exn in
          let music_name = Filename.basename file
            |> Filename.chop_extension
          in
          StringMap.add music_name music acc)
        StringMap.empty
        music_files
      in
      Printf.printf "Audio backend: Recorded (.ogg)\n%!";
      {
        enabled=true;
        sounds;
        to_play=[];
        music;
        synth_engine=No_synth;
      }

let play_fx fx v =
  if not v.enabled then ()
  else
    match v.synth_engine with
    | Synth_mt32 { seq; _ } -> Mt32_seq.play_fx seq fx
    | Synth_opl2 { seq; _ } -> Opl2_seq.play_fx seq fx
    | No_synth -> ()

let play_fx_id n v =
  match Mp_driver.fx_of_int n with
  | Some fx -> play_fx fx v
  | None -> Printf.eprintf "Warning: Unknown FX id %d\n%!" n

let play_sound ?(loop=0) ?time sound v =
  if not v.enabled then ()
  else if is_synth v then ()
  else
    match StringMap.find_opt sound v.sounds with
    | None -> ()
    | Some sound ->
        let time = Option.get_or ~default:(-1) time in
        let channel = -1 in
        Mixer.play_channel_timed channel sound loop time |> ignore

  (* queue for when the current sound finishes *)
let queue_sound ?(loop=0) ?time sound v =
  if not v.enabled then ()
  else if is_synth v then ()
  else
    v.to_play <- v.to_play @ [{sound; time; loop}]

let play_music music v =
  if not v.enabled then ()
  else if is_synth v then ()
  else
    match StringMap.find_opt music v.music with
    | None -> ()
    | Some music -> Mixer.play_music music 1 |> ignore

let stop_music v =
  if not v.enabled then ()
  else
    match v.synth_engine with
    | Synth_mt32 { seq; _ } -> Mt32_seq.stop_all seq
    | Synth_opl2 { seq; _ } -> Opl2_seq.stop_all seq
    | No_synth -> Mixer.halt_music () |> ignore

(* Call this to enable handling of queueing and synth rendering properly. *)
let handle_tick v =
  if not v.enabled then ()
  else
    match v.synth_engine with
    | Synth_mt32 { dev; seq; synth; buf } ->
        let max_queued = samples_per_tick * 4 * 4 in
        while Sdl.get_queued_audio_size dev < max_queued do
          Mt32_seq.tick seq;
          Mp_synth.Mt32.render synth buf ~num_samples:samples_per_tick;
          ignore (Sdl.queue_audio dev buf)
        done
    | Synth_opl2 { dev; seq; synth; buf } ->
        let max_queued = samples_per_tick * 4 * 4 in
        while Sdl.get_queued_audio_size dev < max_queued do
          Opl2_seq.tick seq;
          Mp_synth.Opl2.render synth buf ~num_samples:samples_per_tick;
          ignore (Sdl.queue_audio dev buf)
        done
    | No_synth ->
        if Mixer.playing None then () else (
          match v.to_play with
          | {sound; time; loop}::xs ->
              play_sound ~loop ?time sound v;
              v.to_play <- xs
          | _ -> ()
        )

let pani_create ?dump ?debug ?input ?sound ?exit_on_done sound_engine filename =
  let filename = Paths.resolve_data_path filename in
  let tick_fn () = handle_tick sound_engine in
  let sound =
    if is_synth sound_engine then
      Some Pani_render.{
        play_music=(fun () ->
          Option.iter (fun s -> play_music s sound_engine) sound);
        stop_music=(fun () -> stop_music sound_engine);
        play_fx=(fun n -> play_fx_id n sound_engine);
        tick=tick_fn;
      }
    else
      match sound with
      | None -> None
      | Some s ->
        Some Pani_render.{
          play_music=(fun () -> play_music s sound_engine);
          stop_music=(fun () -> stop_music sound_engine);
          play_fx=(fun _ -> ());
          tick=(fun () -> ());
        }
  in
  Pani_render.create ?dump ?debug ?input ?sound ?exit_on_done filename
