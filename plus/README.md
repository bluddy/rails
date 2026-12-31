# Plus Page for Windows

Build Rails as usual. For the optional second window, run
`cargo build --locked --release --manifest-path plus/Cargo.toml` from
the repository root with a current stable Windows Rust toolchain.
Copy `plus/target/release/RailsPlus.exe` beside the **game executable**
(`rails.exe` in a release, `rails_run.exe` in a Dune build).

Start Rails. The page opens automatically. Use F11 or Reports → Plus Page
to bring it back. Try `--zoom 2` if there is little room beside the game.
Undock lets you move the window independently. The page stores preferences
in `plus-settings.json` beside the executable when the directory is writable.
Remove the helper before launching Rails to opt out.

## Manual

The starting topics use the project's README, feature list and developer
notes. To use your own text, put a UTF-8 file called `manual.txt` beside
the helper and restart Rails. Plain text works as one topic. Start a line
with `# ` to add a heading, or `@ ` to add a page label. Tabs separate cells.

For **Follow the game**, end a heading with a tag in brackets. For example,
`# My construction notes [track]` opens that topic when you switch to
building track. The tags are `setup`, `maps`, `track`, `stations`, `trains`,
`reports`, `markets`, and `career`. The first matching heading wins. A screen
with no match leaves the current topic alone. Turn Follow off to keep
reading through screen changes.

## How it works

Rails sends newline-delimited JSON snapshots to the helper's standard input
through a one-way pipe. The writer can skip obsolete snapshots. The helper
draws with Win32 and GDI and watches for the game process to exit.
Calendar-year train income is tracked in memory. A dash indicates that a
separate total is unavailable after loading a save.
