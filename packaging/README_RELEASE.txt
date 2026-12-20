Railroad Tycoon Remake (OCaml)
===============================

An open-source remake of the classic Railroad Tycoon (1990).

HOW TO RUN:
-----------
1. Copy your original Railroad Tycoon DOS files (.PIC, .PAN, .DTA) into the
   'data' folder.
2. Launch the game:
   - Windows: Double-click 'rails-launcher.exe' (or 'rails.exe' directly)
   - Linux: Run './rails-launcher' / './rails' or double-click the .AppImage
   - macOS: Open 'Rails.app' or run './rails-launcher' / './rails'

COMMAND-LINE OPTIONS:
---------------------
  --zoom N               Display zoom multiplier (default: largest that fits screen)
  --shader NAME          Shader from shaders/*.glsl, or 'auto' (default: none)
  --no-shader            Disable shaders (raw pixels, default)
  --no-adjust-ar         Disable rectangular pixel aspect ratio adjustment
  --no-audio             Disable sound and music
  --audio-backend MODE   Audio backend: auto (MT-32 -> OPL2), mt32, or opl2
  --load N               Load save slot N (0-9)
  --data-dir PATH        Custom path to original game data files
  --rom-dir PATH         Custom path to MT-32 ROM files
  --debug                Enable global debug logging
  --debug-module M       Enable debug logging for specific module(s) (e.g. train,backend)
  --list-debug-modules   List all available logging modules and exit

PROJECT & SOURCE:
-----------------
https://github.com/bluddy/rails
