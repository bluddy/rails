let initialized = ref false

let ensure () =
  if not !initialized then begin
    initialized := true;
    match Engine.Paths.get_env_opt "BOGUE_DIR" with
    | Some _ -> ()
    | None ->
        let themes = Engine.Paths.find_asset_dir "bogue/themes" in
        if Engine.Paths.is_directory themes then
          let abs_themes =
            if Filename.is_relative themes then
              Filename.concat (Sys.getcwd ()) themes
            else themes
          in
          Unix.putenv "BOGUE_DIR" abs_themes
  end

let () = ensure ()
