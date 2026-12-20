# Rails

An OCaml remake of [Railroad Tycoon](https://en.wikipedia.org/wiki/Railroad_Tycoon_(video_game)) (1990). Build railroads, manage trains, compete with AI rivals, and grow your empire across historical regions.

[![OCaml](https://img.shields.io/badge/OCaml-5.x-blue.svg)](https://ocaml.org)
[![License: MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](LICENSE)

See [FEATURES.md](docs/FEATURES.md) for a full list of implemented features.

## Quick Start (Precompiled Releases)

Precompiled packages are available on the [Releases](https://github.com/bluddy/rails/releases) page for Windows, Linux, and macOS:

1. Download the release archive for your OS:
   - **Windows**: `rails-*-windows-x86_64.zip` (includes all required SDL2 & codec DLLs)
   - **Linux**: `rails-*-linux-x86_64.AppImage` (or `.tar.gz`)
   - **macOS**: `rails-*-macos-arm64.zip` / `x86_64.zip`
2. Copy your original Railroad Tycoon DOS files (`*.PIC`, `*.PAN`, `*.DTA`) into the `data/` folder next to the executable/AppImage.
3. Launch the game (`rails.exe` on Windows, double-click the `.AppImage` on Linux, or open `Rails.app` on macOS).

## Prerequisites for Building from Source

- OCaml 5.x with opam
- SDL2 and SDL2_mixer development libraries
- Original Railroad Tycoon DOS files

## Data Files

The game expects original game assets in `./data/` (or specified via `--data-dir <path>`).

## Installation from Source

```bash
opam install . --deps-only
dune build
```

## Running

```bash
# Launcher UI (recommended for configuring options)
dune exec rails-launcher

# New game
dune exec rails

# Load saved game (can also be done via the menu system)
dune exec rails -- --load 0

# With options
dune exec rails -- --zoom 3 --shader crt-hyllian
```

### Command-line options

| Option | Description |
|--------|-------------|
| `--load N` | Load save slot 0–9 |
| `--zoom N` | Display zoom multiplier (default: largest that fits the screen) |
| `--shader NAME` | Shader from `shaders/*.glsl`, or `auto` for screen-matched EGA shader (default: none) |
| `--no-shader` | Disable shaders (raw pixels, default) |
| `--no-adjust-ar` | Disable rectangular pixel aspect ratio adjustment |
| `--no-audio` | Disable audio playback |
| `--audio-backend MODE` | Audio backend: `auto` (default: MT-32 → OPL2), `mt32`, or `opl2` |
| `--data-dir PATH` | Custom path to folder containing original game data |
| `--rom-dir PATH` | Custom path to folder containing MT-32 ROMs (`MT32_CONTROL.ROM`, `MT32_PCM.ROM`) |
| `--debug` | Enable global debug logging |
| `--debug-module MOD` | Enable debug logging for specific module(s) (comma-separated, e.g. `train,backend`) |
| `--list-debug-modules` | List all available logging modules and exit |

## Differences from the Original Game

While aiming to stay faithful to Railroad Tycoon (1990), Rails intentionally diverges in a few areas:

- **Higher station and train limits**: Allows more than 32 stations and 32 trains.
- **Improved track graph algorithm**: Uses a more robust graph algorithm for routing, so breaks in the track graph cause far fewer issues than in the original game.
- **Controls**: Uses `WASD` (plus `Q`/`E`/`Z`/`C` diagonals), arrow keys, or the numeric keypad (`1`–`9`) for movement and track building (`Shift` + direction). Single/double track is toggled with `Shift+1` / `Shift+2` (or via the **Build** menu) instead of `Shift+S` / `Shift+D`.
- **Cheat menu**: The Cheat menu is disabled by default and is only available as a debug-only feature in dev builds (`--debug`); it is removed from release builds.
- **Bugfixes & visual improvements**: Includes fixes for gameplay bugs, animation issues, and graphical bugs present in the original DOS game.
- **100-year limit**: The 100-year limit still applies, as it gives the game a clear purpose and endpoint.

## Project structure

- `src/rails_lib/` — Main library
  - `backend/` — Game logic (trains, stations, AI, economy)
  - `ui/` — Menus, rendering, fonts, textures
  - `anim/` — PANI animation format
  - `utils/` — Rendering, image loading, sound
- `shaders/` — GLSL shaders for display
- [technical_documentation.md](docs/technical_documentation.md) — Architecture and design details

## Development

```bash
dune runtest
dune build @doc
```

## License

MIT — see [LICENSE](LICENSE).

## Future
Unlike the original, the game is built with fronted-backend separation, so in theory it could be made to support >1 player.

