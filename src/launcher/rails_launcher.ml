open Containers
let () = Bogue_init.ensure ()
module W = Bogue.Widget
module L = Bogue.Layout
module Main = Bogue.Main
module Select = Bogue.Select
module File = Bogue.File
module Popup = Bogue.Popup
module Tabs = Bogue.Tabs
module Draw = Bogue.Draw
module Space = Bogue.Space

type shader_choice =
  | Default_shader
  | No_shader
  | Named_shader of string

type audio_backend_choice =
  | Audio_auto
  | Audio_mt32
  | Audio_opl2
  | Audio_ogg

type config = {
  data_dir : string option;
  rom_dir : string option;
  shader : shader_choice;
  zoom : int option;
  adjust_ar : bool;
  audio : bool;
  audio_backend : audio_backend_choice;
  load_slot : int option;
}

let default_config =
  {
    data_dir = None;
    rom_dir = None;
    shader = No_shader;
    zoom = None;
    adjust_ar = true;
    audio = true;
    audio_backend = Audio_auto;
    load_slot = None;
  }

let required_data_files =
  [
    "EASTUS.PIC";
    "WESTUS.PIC";
    "CITIES0.DTA";
    "SPRITES.PIC";
    "TRACKS.PIC";
    "TITLEM.PAN";
    "FONTS.RR";
  ]

(* --- Config Persistence --- *)

let ensure_dir dir =
  let rec mkdir_p d =
    if String.is_empty d || String.equal d "." || String.equal d "/" then ()
    else if Sys.file_exists d then ()
    else begin
      let parent = Filename.dirname d in
      if not (String.equal parent d) then mkdir_p parent;
      try Unix.mkdir d 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ()
    end
  in
  mkdir_p dir

let config_dir () =
  if Sys.win32 then
    match Engine.Paths.get_env_opt "APPDATA" with
    | Some appdata -> Filename.concat appdata "Rails"
    | None -> Engine.Paths.exe_dir
  else
    match Engine.Paths.get_env_opt "HOME" with
    | Some home when Sys.file_exists (Filename.concat home "Library/Application Support") ->
        Filename.concat home "Library/Application Support/Rails"
    | Some home ->
        let base =
          match Engine.Paths.get_env_opt "XDG_CONFIG_HOME" with
          | Some xdg -> xdg
          | None -> Filename.concat home ".config"
        in
        Filename.concat base "rails"
    | None -> Engine.Paths.exe_dir

let config_path () = Filename.concat (config_dir ()) "launcher.json"

let shader_to_json = function
  | Default_shader -> `String "default"
  | No_shader -> `String "none"
  | Named_shader s -> `String ("named:" ^ s)

let shader_of_json = function
  | `String "default" | `String "auto" -> Default_shader
  | `String s when String.starts_with ~prefix:"named:" s ->
      Named_shader (String.sub s 6 (String.length s - 6))
  | _ -> No_shader

let audio_backend_to_json = function
  | Audio_auto -> `String "auto"
  | Audio_mt32 -> `String "mt32"
  | Audio_opl2 -> `String "opl2"
  | Audio_ogg -> `String "ogg"

let audio_backend_of_json = function
  | `String "mt32" -> Audio_mt32
  | `String "opl2" -> Audio_opl2
  | `String "ogg" -> Audio_ogg
  | _ -> Audio_auto

let save_config cfg =
  try
    let dir = config_dir () in
    ensure_dir dir;
    let json =
      `Assoc
        [
          ( "data_dir",
            match cfg.data_dir with Some d -> `String d | None -> `Null );
          ( "rom_dir",
            match cfg.rom_dir with Some d -> `String d | None -> `Null );
          ("shader", shader_to_json cfg.shader);
          ("zoom", match cfg.zoom with Some z -> `Int z | None -> `Null);
          ("adjust_ar", `Bool cfg.adjust_ar);
          ("audio", `Bool cfg.audio);
          ("audio_backend", audio_backend_to_json cfg.audio_backend);
          ( "load_slot",
            match cfg.load_slot with Some n -> `Int n | None -> `Null );
        ]
    in
    Yojson.Safe.to_file (config_path ()) json
  with _ -> ()

let load_config () =
  let path = config_path () in
  if not (Sys.file_exists path) then default_config
  else
    try
      let json = Yojson.Safe.from_file path in
      let open Yojson.Safe.Util in
      let data_dir =
        match json |> member "data_dir" with
        | `String s when not (String.is_empty (String.trim s)) -> Some s
        | _ -> None
      in
      let rom_dir =
        match json |> member "rom_dir" with
        | `String s when not (String.is_empty (String.trim s)) -> Some s
        | _ -> None
      in
      let shader = json |> member "shader" |> shader_of_json in
      let zoom =
        match json |> member "zoom" with
        | `Int z when z >= 1 && z <= 6 -> Some z
        | _ -> None
      in
      let adjust_ar =
        match json |> member "adjust_ar" with `Bool b -> b | _ -> true
      in
      let audio =
        match json |> member "audio" with `Bool b -> b | _ -> true
      in
      let audio_backend =
        json |> member "audio_backend" |> audio_backend_of_json
      in
      let load_slot =
        match json |> member "load_slot" with
        | `Int n when n >= 0 && n <= 9 -> Some n
        | _ -> None
      in
      { data_dir; rom_dir; shader; zoom; adjust_ar; audio; audio_backend; load_slot }
    with _ -> default_config

(* --- Asset & Executable Discovery --- *)

let discover_shaders () =
  let dir = Engine.Paths.find_asset_dir "shaders" in
  if not (Engine.Paths.is_directory dir) then []
  else
    try
      Sys.readdir dir |> Array.to_list
      |> List.filter (fun f -> Filename.check_suffix f ".glsl")
      |> List.map Filename.chop_extension
      |> List.sort String.compare
    with _ -> []

let find_rails_exe () =
  let exe_name = if Sys.win32 then "rails.exe" else "rails" in
  let candidates =
    [
      Filename.concat Engine.Paths.exe_dir exe_name;
      Filename.concat Engine.Paths.exe_dir "rails_run.exe";
      Filename.concat (Filename.dirname Engine.Paths.exe_dir) "rails_run.exe";
      Filename.concat "." exe_name;
    ]
  in
  match List.find_opt Sys.file_exists candidates with
  | Some p -> Some p
  | None -> None

let build_args cfg =
  let args = ref [] in
  let add a = args := !args @ [ a ] in
  let add2 a b = args := !args @ [ a; b ] in
  (match cfg.data_dir with
  | Some d when not (String.is_empty (String.trim d)) -> add2 "--data-dir" d
  | _ -> ());
  (match cfg.rom_dir with
  | Some d when not (String.is_empty (String.trim d)) -> add2 "--rom-dir" d
  | _ -> ());
  (match cfg.shader with
  | No_shader -> ()
  | Default_shader -> add2 "--shader" "auto"
  | Named_shader name -> add2 "--shader" name);
  (match cfg.zoom with
  | Some z -> add2 "--zoom" (string_of_int z)
  | None -> ());
  if not cfg.adjust_ar then add "--no-adjust-ar";
  if not cfg.audio then add "--no-audio"
  else (
    match cfg.audio_backend with
    | Audio_auto -> ()
    | Audio_mt32 -> add2 "--audio-backend" "mt32"
    | Audio_opl2 -> add2 "--audio-backend" "opl2"
    | Audio_ogg -> add2 "--audio-backend" "ogg");
  (match cfg.load_slot with
  | Some n -> add2 "--load" (string_of_int n)
  | None -> ());
  !args

let spawn_rails exe args =
  let argv = Array.of_list (exe :: args) in
  let _pid =
    Unix.create_process exe argv Unix.stdin Unix.stdout Unix.stderr
  in
  ()

let picker_open = ref false

let run_process_capture prog args =
  let argv = Array.of_list (prog :: args) in
  let r_fd, w_fd = Unix.pipe () in
  let null_in = Unix.openfile (if Sys.win32 then "NUL" else "/dev/null") [ Unix.O_RDONLY ] 0 in
  let pid = Unix.create_process prog argv null_in w_fd Unix.stderr in
  Unix.close null_in;
  Unix.close w_fd;
  let ic = Unix.in_channel_of_descr r_fd in
  let buf = Buffer.create 128 in
  (try
     while true do
       Buffer.add_string buf (input_line ic);
       Buffer.add_char buf '\n'
     done
   with End_of_file -> ());
  close_in ic;
  let _, status = Unix.waitpid [] pid in
  match status with
  | Unix.WEXITED 0 ->
      let s = String.trim (Buffer.contents buf) in
      if String.is_empty s then None else Some s
  | _ -> None

let pick_directory_native ~start_dir =
  let abs_start =
    if Filename.is_relative start_dir then Filename.concat (Sys.getcwd ()) start_dir
    else start_dir
  in
  if Sys.win32 then
    let escaped = String.replace ~sub:"'" ~by:"''" abs_start in
    let script =
      Printf.sprintf
        "Add-Type -AssemblyName System.Windows.Forms; \
         $f = New-Object System.Windows.Forms.Form -Property @{TopMost=$true}; \
         $d = New-Object System.Windows.Forms.FolderBrowserDialog; \
         $d.SelectedPath = '%s'; \
         if ($d.ShowDialog($f) -eq [System.Windows.Forms.DialogResult]::OK) { Write-Output $d.SelectedPath }; \
         $f.Dispose()"
        escaped
    in
    run_process_capture "powershell.exe" [ "-STA"; "-NoProfile"; "-Command"; script ]
  else if Sys.file_exists "/usr/bin/osascript" then
    let script = "POSIX path of (choose folder)" in
    run_process_capture "osascript" [ "-e"; script ]
  else
    match run_process_capture "zenity" [ "--file-selection"; "--directory"; "--filename=" ^ abs_start ^ "/" ] with
    | Some _ as res -> res
    | None -> run_process_capture "kdialog" [ "--getexistingdirectory"; abs_start ]

let pick_directory ~dst:_ ~start_dir on_selected =
  if !picker_open then ()
  else begin
    picker_open := true;
    ignore
      (Thread.create
         (fun () ->
           let res =
             try pick_directory_native ~start_dir with _ -> None
           in
           Bogue.Sync.push (fun () ->
               picker_open := false;
               match res with
               | Some dir -> on_selected dir
               | None -> ()))
         ())
  end

(* --- UI Helpers --- *)

let validate_data_dir dir_opt =
  let custom_dir =
    match dir_opt with
    | Some s when not (String.is_empty (String.trim s)) -> Some (String.trim s)
    | _ -> None
  in
  match Engine.Paths.check_data_files ?data_dir:custom_dir required_data_files with
  | Ok () ->
      let resolved = Engine.Paths.get_data_dir ?custom_dir () in
      (true, Printf.sprintf "Data files OK (%s)" resolved)
  | Error (missing, checked_dir) ->
      ( false,
        Printf.sprintf "Missing %s in %s" missing checked_dir )

let validate_rom_dir rom_opt data_opt =
  let rom_candidates = [ ("MT32_CONTROL.ROM", "MT32_PCM.ROM"); ("CM32L_CONTROL.ROM", "CM32L_PCM.ROM") ] in
  let search_dirs =
    let rom_d =
      match rom_opt with
      | Some s when not (String.is_empty (String.trim s)) -> [ String.trim s ]
      | _ -> []
    in
    let data_d =
      let custom_dir =
        match data_opt with
        | Some s when not (String.is_empty (String.trim s)) -> Some (String.trim s)
        | _ -> None
      in
      [ Engine.Paths.get_data_dir ?custom_dir (); Engine.Paths.find_asset_dir "roms" ]
    in
    rom_d @ data_d
  in
  let check_dir dir =
    List.exists
      (fun (c, p) ->
        Sys.file_exists (Filename.concat dir c)
        && Sys.file_exists (Filename.concat dir p))
      rom_candidates
  in
  match List.find_opt check_dir search_dirs with
  | Some dir -> (true, Printf.sprintf "MT-32 ROMs OK (%s)" dir)
  | None -> (false, "MT-32 disabled (MT32_CONTROL.ROM + MT32_PCM.ROM not found)")

let bold_style = Tsdl_ttf.Ttf.Style.bold
let ok_color = Draw.opaque (Draw.find_color "forestgreen")
let err_color = Draw.opaque (Draw.find_color "crimson")

let () =
  let state = ref (load_config ()) in
  let shaders = discover_shaders () in

  (* Shader options *)
  let shader_choices =
    [ No_shader; Default_shader ]
    @ List.map (fun s -> Named_shader s) shaders
  in
  let shader_labels =
    Array.of_list
      ([ "None (Unfiltered pixels)"; "Auto (EGA shader)" ]
      @ shaders)
  in
  let shader_to_idx s =
    match
      List.find_idx
        (fun c ->
          match (c, s) with
          | Default_shader, Default_shader -> true
          | No_shader, No_shader -> true
          | Named_shader a, Named_shader b -> String.equal a b
          | _ -> false)
        shader_choices
    with
    | Some (i, _) -> i
    | None -> 0
  in

  (* Zoom options *)
  let zoom_choices = [ None; Some 1; Some 2; Some 3; Some 4; Some 5; Some 6 ] in
  let zoom_labels =
    [|
      "Auto (Fit screen)";
      "1x (320x200)";
      "2x (640x400)";
      "3x (960x600)";
      "4x (1280x800)";
      "5x (1600x1000)";
      "6x (1920x1200)";
    |]
  in
  let zoom_to_idx z =
    match
      List.find_idx (fun c -> Option.equal Int.equal c z) zoom_choices
    with
    | Some (i, _) -> i
    | None -> 0
  in

  (* Audio backend options (MT-32 only available when ROMs are found) *)
  let audio_options ~roms_ok =
    if roms_ok then
      ( [ Audio_auto; Audio_mt32; Audio_opl2 ],
        [|
          "Auto (MT-32 -> OPL2)";
          "MT-32 (Munt)";
          "OPL2 (AdLib / Nuked-OPL3)";
        |] )
    else
      ( [ Audio_opl2 ],
        [|
          "OPL2 (AdLib / Nuked-OPL3)";
        |] )
  in
  let audio_to_idx choices b =
    match
      List.find_idx
        (fun c ->
          match (c, b) with
          | Audio_auto, Audio_auto
          | Audio_mt32, Audio_mt32
          | Audio_opl2, Audio_opl2
          | Audio_ogg, Audio_ogg -> true
          | _ -> false)
        choices
    with
    | Some (i, _) -> i
    | None -> 0
  in

  (* Save slot options *)
  let slot_choices =
    None :: List.init 10 (fun i -> Some i)
  in
  let slot_labels =
    Array.of_list
      ("New Game"
      :: List.init 10 (fun i ->
             let fname = Printf.sprintf "game%d.sav" i in
             if Sys.file_exists fname then
               Printf.sprintf "Load Slot %d (saved)" i
             else Printf.sprintf "Load Slot %d" i))
  in
  let slot_to_idx s =
    match
      List.find_idx (fun c -> Option.equal Int.equal c s) slot_choices
    with
    | Some (i, _) -> i
    | None -> 0
  in

  (* Widgets *)
  let title_lbl =
    W.label ~size:16 ~style:bold_style "Railroad Tycoon Launcher"
  in

  let initial_data_text =
    match !state.data_dir with
    | Some d -> d
    | None -> Engine.Paths.get_data_dir ()
  in
  let data_input =
    W.text_input ~text:initial_data_text
      ~prompt:"Path to original Railroad Tycoon data folder..." ()
  in
  let browse_btn = W.button "Browse..." in
  let data_status_lbl = W.label ~size:12 "" in

  let initial_rom_text = Option.get_or ~default:"" !state.rom_dir in
  let rom_input =
    W.text_input ~text:initial_rom_text
      ~prompt:"Optional folder for MT32_CONTROL.ROM + MT32_PCM.ROM..." ()
  in
  let rom_browse_btn = W.button "Browse..." in
  let rom_status_lbl = W.label ~size:12 "" in
  let roms_ok_ref = ref false in

  let make_audio_select ~roms_ok =
    let choices, labels = audio_options ~roms_ok in
    if not roms_ok && (match !state.audio_backend with Audio_mt32 | Audio_ogg -> true | _ -> false) then
      state := { !state with audio_backend = Audio_opl2 };
    let idx = audio_to_idx choices !state.audio_backend in
    Select.create labels idx ~action:(fun i ->
        let choice = List.nth choices i in
        state := { !state with audio_backend = choice })
  in
  let audio_box = L.flat [ make_audio_select ~roms_ok:false ] in

  let refresh_rom_status ~sync () =
    let rtxt = String.trim (W.get_text rom_input) in
    let rom_opt = if String.is_empty rtxt then None else Some rtxt in
    let dtxt = String.trim (W.get_text data_input) in
    let data_opt = if String.is_empty dtxt then None else Some dtxt in
    state := { !state with rom_dir = rom_opt };
    let is_ok, msg = validate_rom_dir rom_opt data_opt in
    W.set_text rom_status_lbl msg;
    let lbl = W.get_label rom_status_lbl in
    let muted = Draw.opaque (Draw.find_color "dimgray") in
    Bogue.Label.set_fg_color lbl (if is_ok then ok_color else muted);
    if not (Bool.equal is_ok !roms_ok_ref) then begin
      roms_ok_ref := is_ok;
      L.set_rooms audio_box ~sync [ make_audio_select ~roms_ok:is_ok ]
    end
  in

  let refresh_data_status ?(sync = false) () =
    let txt = String.trim (W.get_text data_input) in
    let dir_opt =
      if String.is_empty txt then None else Some txt
    in
    state := { !state with data_dir = dir_opt };
    let is_ok, msg = validate_data_dir dir_opt in
    W.set_text data_status_lbl msg;
    let lbl = W.get_label data_status_lbl in
    Bogue.Label.set_fg_color lbl (if is_ok then ok_color else err_color);
    refresh_rom_status ~sync ()
  in
  refresh_data_status ~sync:false ();

  (* Update status when text inputs change *)
  let on_data_input _ _ _ = refresh_data_status ~sync:true () in
  let c_data =
    W.connect_main data_input data_input on_data_input
      Bogue.Trigger.[ key_up; text_input ]
  in
  let on_rom_input _ _ _ = refresh_rom_status ~sync:true () in
  let c_rom =
    W.connect_main rom_input rom_input on_rom_input
      Bogue.Trigger.[ key_up; text_input ]
  in

  (* Select containers so Restore Defaults can reset dropdowns cleanly *)
  let make_shader_select idx =
    Select.create shader_labels idx ~action:(fun i ->
        let choice = List.nth shader_choices i in
        state := { !state with shader = choice })
  in
  let shader_box = L.flat [ make_shader_select (shader_to_idx !state.shader) ] in

  let make_zoom_select idx =
    Select.create zoom_labels idx ~action:(fun i ->
        let choice = List.nth zoom_choices i in
        state := { !state with zoom = choice })
  in
  let zoom_box = L.flat [ make_zoom_select (zoom_to_idx !state.zoom) ] in

  let make_slot_select idx =
    Select.create slot_labels idx ~action:(fun i ->
        let choice = List.nth slot_choices i in
        state := { !state with load_slot = choice })
  in
  let slot_box = L.flat [ make_slot_select (slot_to_idx !state.load_slot) ] in

  let ar_check, ar_lbl =
    W.check_box_with_label "Adjust aspect ratio (DOS pixels)"
  in
  W.set_state ar_check !state.adjust_ar;
  let on_ar _ _ _ =
    state := { !state with adjust_ar = W.get_state ar_check }
  in
  let c_ar =
    W.connect_main ar_check ar_check on_ar [ Bogue.Trigger.var_changed ]
  in

  let audio_check, audio_lbl =
    W.check_box_with_label "Enable audio"
  in
  W.set_state audio_check !state.audio;
  let on_audio _ _ _ =
    state := { !state with audio = W.get_state audio_check }
  in
  let c_audio =
    W.connect_main audio_check audio_check on_audio [ Bogue.Trigger.var_changed ]
  in

  (* Buttons *)
  let defaults_btn = W.button "Restore Defaults" in
  let launch_btn = W.button "Launch Game" in
  let quit_btn = W.button "Quit" in

  (* Layout *)
  let label_w = 110 in
  let row lbl_text content =
    let lbl = L.resident ~w:label_w (W.label ~style:bold_style lbl_text) in
    L.flat ~align:Draw.Center ~sep:8 [ lbl; content ]
  in

  let data_row =
    L.flat ~align:Draw.Center ~sep:6
      [ L.resident ~w:280 data_input; L.resident browse_btn ]
  in
  let data_section =
    L.tower ~sep:2
      [
        row "Data Dir:" data_row;
        L.flat ~sep:8
          [ L.empty ~w:label_w ~h:1 (); L.resident ~w:360 data_status_lbl ];
      ]
  in

  let rom_row =
    L.flat ~align:Draw.Center ~sep:6
      [ L.resident ~w:280 rom_input; L.resident rom_browse_btn ]
  in
  let rom_section =
    L.tower ~sep:2
      [
        row "MT-32 ROMs:" rom_row;
        L.flat ~sep:8
          [ L.empty ~w:label_w ~h:1 (); L.resident ~w:360 rom_status_lbl ];
      ]
  in

  let buttons_row =
    L.flat ~align:Draw.Center ~sep:10
      [
        L.resident defaults_btn;
        Space.hfill ();
        L.resident quit_btn;
        L.resident launch_btn;
      ]
  in

  let general_tab =
    L.tower ~margins:8 ~sep:8
      [
        data_section;
        rom_section;
        row "Audio:" audio_box;
        L.flat ~align:Draw.Center ~sep:6
          [ L.resident audio_check; L.resident audio_lbl ];
        row "Start Mode:" slot_box;
      ]
  in

  let display_tab =
    L.tower ~margins:8 ~sep:8
      [
        row "Shader:" shader_box;
        row "Display Zoom:" zoom_box;
        L.flat ~align:Draw.Center ~sep:6
          [ L.resident ar_check; L.resident ar_lbl ];
      ]
  in

  let tabs_list =
    [ ("General", general_tab); ("Display", display_tab) ]
  in
  let debug_mode = Array.exists (String.equal "--debug") Sys.argv in
  let jukebox_sound : Engine.Sound.t option ref = ref None in
  let jukebox_backend_ref : Engine.Sound.backend option ref = ref None in
  let jukebox_mutex = Mutex.create () in
  let jukebox_thread_started = ref false in
  let jukebox_running = ref true in
  let start_jukebox_thread () =
    if not !jukebox_thread_started then begin
      jukebox_thread_started := true;
      ignore
        (Thread.create
           (fun () ->
             while !jukebox_running do
               Mutex.lock jukebox_mutex;
               (try Option.iter Engine.Sound.handle_tick !jukebox_sound with _ -> ());
               Mutex.unlock jukebox_mutex;
               Thread.delay 0.01
             done)
           ())
    end
  in
  let get_or_init_jukebox_sound () =
    let desired_backend =
      match !state.audio_backend with
      | Audio_auto -> Engine.Sound.Auto
      | Audio_mt32 -> Engine.Sound.Mt32
      | Audio_opl2 -> Engine.Sound.Opl2
      | Audio_ogg -> Engine.Sound.Ogg
    in
    match !jukebox_sound, !jukebox_backend_ref with
    | Some s, Some b
      when (match b, desired_backend with
            | Engine.Sound.Auto, Engine.Sound.Auto
            | Engine.Sound.Mt32, Engine.Sound.Mt32
            | Engine.Sound.Opl2, Engine.Sound.Opl2
            | Engine.Sound.Ogg, Engine.Sound.Ogg -> true
            | _ -> false) -> Some s
    | _ ->
        let dtxt = String.trim (W.get_text data_input) in
        if not (String.is_empty dtxt) then Unix.putenv "RAILS_DATA_DIR" dtxt;
        let rtxt = String.trim (W.get_text rom_input) in
        if not (String.is_empty rtxt) then Unix.putenv "RAILS_ROM_DIR" rtxt;
        (try
           let s = Engine.Sound.init ~backend:desired_backend () in
           Mutex.lock jukebox_mutex;
           jukebox_sound := Some s;
           jukebox_backend_ref := Some desired_backend;
           Mutex.unlock jukebox_mutex;
           start_jukebox_thread ();
           Some s
         with _ -> None)
  in
  let tabs_list =
    if not debug_mode then tabs_list
    else
      let jb_status = W.label ~size:12 "Click any FX to play (uses current Audio & Data Dir settings)" in
      let all_fx =
        List.init 23 (fun i ->
            match Engine.Mp_driver.fx_of_int i with
            | Some fx -> (i, fx)
            | None -> (i, Engine.Mp_driver.Stop_all))
      in
      let play_one i fx =
        match get_or_init_jukebox_sound () with
        | None -> W.set_text jb_status "Failed to initialize audio (check Data Dir)"
        | Some s ->
            Mutex.lock jukebox_mutex;
            Engine.Sound.stop_music s;
            Engine.Sound.play_fx fx s;
            Mutex.unlock jukebox_mutex;
            W.set_text jb_status
              (Printf.sprintf "Playing fx[%d]: %s" i (Engine.Mp_driver.fx_to_string fx))
      in
      let make_btn (i, fx) =
        let label = Printf.sprintf "%2d: %s" i (Engine.Mp_driver.fx_to_string fx) in
        let btn = W.button label in
        W.on_button_release btn ~release:(fun _ -> play_one i fx);
        L.resident ~w:210 btn
      in
      let col1, rest1 = List.take_drop 8 all_fx in
      let col2, col3 = List.take_drop 8 rest1 in
      let stop_btn = W.button "Stop All" in
      W.on_button_release stop_btn ~release:(fun _ ->
          match !jukebox_sound with
          | Some s ->
              Mutex.lock jukebox_mutex;
              Engine.Sound.stop_music s;
              Mutex.unlock jukebox_mutex;
              W.set_text jb_status "Stopped"
          | None -> ());
      let jb_backend = ref !state.audio_backend in
      let jb_backend_choices = [ Audio_opl2; Audio_mt32 ] in
      let jb_backend_labels = [| "OPL2 (AdLib)"; "MT-32 (Munt)" |] in
      let jb_backend_idx = match !jb_backend with Audio_mt32 -> 1 | _ -> 0 in
      let jb_backend_select =
        Select.create jb_backend_labels jb_backend_idx ~action:(fun i ->
            jb_backend := List.nth jb_backend_choices i;
            state := { !state with audio_backend = !jb_backend })
      in
      let jukebox_tab =
        L.tower ~margins:8 ~sep:6
          [
            L.flat ~align:Draw.Center ~sep:8
              [ L.resident (W.label ~style:bold_style "Backend:"); jb_backend_select ];
            L.flat ~sep:6
              [
                L.tower ~sep:4 (List.map make_btn col1);
                L.tower ~sep:4 (List.map make_btn col2);
                L.tower ~sep:4 (List.map make_btn col3);
              ];
            L.flat ~align:Draw.Center ~sep:8
              [ L.resident stop_btn; L.resident ~w:420 jb_status ];
          ]
      in
      tabs_list @ [ ("Jukebox", jukebox_tab) ]
  in

  let tabs = Tabs.create ~expand:true tabs_list in

  let root_layout =
    L.tower ~margins:12 ~sep:8
      [
        L.resident title_lbl;
        tabs;
        buttons_row;
      ]
  in

  (* Button Actions *)
  W.on_button_release browse_btn ~release:(fun _ ->
      let start_dir =
        let cur = String.trim (W.get_text data_input) in
        if Engine.Paths.is_directory cur then cur else "."
      in
      pick_directory ~dst:root_layout ~start_dir (fun selected ->
          W.set_text data_input selected;
          refresh_data_status ~sync:true ()));

  W.on_button_release rom_browse_btn ~release:(fun _ ->
      let start_dir =
        let cur = String.trim (W.get_text rom_input) in
        if Engine.Paths.is_directory cur then cur else "."
      in
      pick_directory ~dst:root_layout ~start_dir (fun selected ->
          W.set_text rom_input selected;
          refresh_rom_status ~sync:true ()));

  W.on_button_release defaults_btn ~release:(fun _ ->
      state := default_config;
      W.set_text data_input (Engine.Paths.get_data_dir ());
      W.set_text rom_input "";
      refresh_data_status ~sync:true ();
      W.set_state ar_check default_config.adjust_ar;
      W.set_state audio_check default_config.audio;
      L.set_rooms shader_box ~sync:true
        [ make_shader_select (shader_to_idx default_config.shader) ];
      L.set_rooms zoom_box ~sync:true
        [ make_zoom_select (zoom_to_idx default_config.zoom) ];
      L.set_rooms audio_box ~sync:true
        [ make_audio_select ~roms_ok:!roms_ok_ref ];
      L.set_rooms slot_box ~sync:true
        [ make_slot_select (slot_to_idx default_config.load_slot) ]);

  W.on_button_release quit_btn ~release:(fun _ -> raise Main.Exit);

  W.on_button_release launch_btn ~release:(fun _ ->
      let txt = String.trim (W.get_text data_input) in
      let data_dir = if String.is_empty txt then None else Some txt in
      let rtxt = String.trim (W.get_text rom_input) in
      let rom_dir = if String.is_empty rtxt then None else Some rtxt in
      let cfg =
        {
          !state with
          data_dir;
          rom_dir;
          adjust_ar = W.get_state ar_check;
          audio = W.get_state audio_check;
        }
      in
      save_config cfg;
      match find_rails_exe () with
      | None ->
          Popup.info
            "Could not find the 'rails' game executable in the current directory."
            root_layout
      | Some exe ->
          (try
             spawn_rails exe (build_args cfg);
             raise Main.Exit
           with
          | Main.Exit -> raise Main.Exit
          | exn ->
              Popup.info
                (Printf.sprintf "Failed to launch game:\n%s"
                   (Printexc.to_string exn))
                root_layout));

  let shortcuts = Main.shortcuts_of_list [ Main.exit_on_escape ] in
  let board =
    Main.of_layout ~shortcuts ~connections:[ c_data; c_rom; c_ar; c_audio ]
      root_layout
  in
  let icon_set = ref false in
  let before_display () =
    if not !icon_set then begin
      icon_set := true;
      match Tsdl.Sdl.get_window_from_id 1 with
      | Ok win -> Engine.Renderer.set_window_icon win
      | Error _ -> ()
    end
  in
  Main.run ~before_display board;
  jukebox_running := false
