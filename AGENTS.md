# Agent notes

## Enchant only

Write all code in Enchant, including tests, scripts, build tools, and helpers. Do not add code in any other language, even inline or in existing files.

## Interactive development

The README's [Develop in the open window](README.md#develop-in-the-open-window) section is the reference for `jolt dev`, `jolt eval`, and the `cloncher.dev` helpers. These notes cover what an agent shell needs on top of it.

- Run every `jolt` command through the Nix shell: `direnv exec . jolt …`. Agent shells don't load `.envrc`, and without the pinned Mesa the window never draws.
- Only one dev window runs at a time: `jolt dev` exits with status 1 when `.nrepl-port` points at a live nREPL. Reuse the running window with `direnv exec . jolt eval desktop --ns user -e '(cloncher.dev/reload!)'`.
- `jolt dev` blocks until the window closes. Start it as a background service, ready on the log line `Cloncher Dev nREPL on`.
- Bring the window to the user with `niri msg action focus-window --id <id>`, using the ID from `niri msg windows`.
- `(cloncher.dev/screenshot!)` returns the absolute path of a PNG under `.dev/screenshots/`. Read that file to see the window.
- To stop, kill both the `jolt dev` parent and its `jolt -Srepro -M:dev` child, then confirm `Cloncher Dev` is gone from `niri msg windows`.
