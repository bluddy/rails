open Arg

module Pani_render = Engine.Pani_render
module Pani = Engine.Pani
module Mainloop = Engine.Mainloop
module Renderer = Engine.Renderer

type actions = [ `Font | `Pic | `Cat | `Pani | `City | `Game | `LoadGame]

let file = ref ""
let file_slot = ref 0
let mode : actions ref = ref `Game
let dump = ref false
let debugger = ref false
let zoom = ref (None : int option)
let adjust_ar = ref true
let shader = ref Renderer.No_shader
let audio = ref true
let audio_backend = ref Engine.Sound.Auto
let debug_modules = ref []
let list_modules = ref false

let set v f =
  file := f;
  mode := v

let set_slot v n =
  file_slot := n;
  mode := v

let arglist =
  [
    "--font", String (set `Font), "Run the specified font";
    "--pic", String (set `Pic), "Convert .PIC to png";
    "--cat", String (set `Cat), "Write files in .CAT file";
    "--pani", String (set `Pani), "Run the PANI file";
    "--city", String (set `City), "Dump city info file";
    "--dump", Set dump, "Dump the file";
    "--debug", Set debugger, "Enable debug mode and logging";
    "--debug-module", String (fun s -> debug_modules := s :: !debug_modules), "Enable debug logging for specific module(s) (comma-separated, e.g. train,backend)";
    "--list-debug-modules", Set list_modules, "List all available logging modules and exit";
    "--load", Int (set_slot `LoadGame), "Load a save file";
    "--zoom", Int (fun x -> zoom := Some x), "Display zoom multiplier (default: largest that fits the screen)";
    "--no-adjust-ar", Clear adjust_ar, "Disable rectangular pixel aspect ratio adjustment";
    "--shader", String (fun s ->
        shader := match String.lowercase_ascii s with
          | "auto" | "default" -> Renderer.Default
          | "none" -> Renderer.No_shader
          | _ -> Renderer.Named s),
      "Shader from shaders/*.glsl, or 'auto' for screen-matched EGA shader (default: none)";
    "--no-shader", Unit (fun () -> shader := Renderer.No_shader), "Disable shaders (raw pixels, default)";
    "--no-audio", Clear audio, "Disable audio";
    "--audio-backend", String (fun s ->
        audio_backend := match String.lowercase_ascii s with
          | "mt32" | "munt" -> Engine.Sound.Mt32
          | "opl" | "opl2" | "adlib" -> Engine.Sound.Opl2
          | "ogg" | "recorded" -> Engine.Sound.Ogg
          | _ -> Engine.Sound.Auto),
      "Audio backend: auto (default: mt32 -> opl2 -> ogg), mt32, opl2, or ogg";
    "--data-dir", String (fun s -> Unix.putenv "RAILS_DATA_DIR" s), "Path to directory containing game data files";
    "--rom-dir", String (fun s -> Unix.putenv "RAILS_ROM_DIR" s), "Path to directory containing MT-32 ROM files";
  ]

let check_data () =
  let required = [ "EASTUS.PIC"; "WESTUS.PIC"; "CITIES0.DTA"; "SPRITES.PIC"; "TRACKS.PIC"; "TITLEM.PAN"; "FONTS.RR" ] in
  match Engine.Paths.check_data_files required with
  | Ok () -> ()
  | Error (missing, dir) ->
      let msg =
        Printf.sprintf
          "Railroad Tycoon data files not found!\n\n\
           Checked directory:\n  %s\n\n\
           Missing file:\n  %s\n\n\
           Please place the original DOS Railroad Tycoon files (*.PIC, *.PAN, *.DTA, FONTS.RR)\n\
           into the 'data' directory (or run with --data-dir <path>)."
          dir missing
      in
      Engine.Paths.report_fatal_error ~title:"Railroad Tycoon - Missing Game Data" ~message:msg;
      exit 1

let main () =
  parse arglist (fun _ -> ()) "Usage";
  if !list_modules then begin
    Game_modules.list_logging_modules ();
    exit 0
  end;
  match !mode with
  | `Font -> Fonts.main !file
  | `Pic  -> Engine.Pic.png_of_file !file | `Cat -> Engine.Cat_file.of_file ~dump:true !file |> ignore
  | `Pani when !debugger && !dump ->
      Mainloop.main @@ Pani_render.debugger ~dump:true ~filename:!file
  | `Pani when !dump -> Pani.dump_file !file
  | `Pani when !debugger ->
      Mainloop.main @@ Pani_render.debugger ~filename:!file
  | `Pani ->
      Mainloop.main @@ Pani_render.standalone ~filename:!file
  | `City -> Mapgen.load_city_list WestUS |> ignore
  | `Game ->
      check_data ();
      Game_modules.run ~debug:!debugger ~debug_modules:!debug_modules ?zoom:!zoom ~adjust_ar:!adjust_ar ~audio:!audio ~audio_backend:!audio_backend ~shader:!shader ()
  | `LoadGame ->
      check_data ();
      Game_modules.run ~debug:!debugger ~debug_modules:!debug_modules ~load:!file_slot ?zoom:!zoom ~adjust_ar:!adjust_ar ~audio:!audio ~audio_backend:!audio_backend ~shader:!shader ()

