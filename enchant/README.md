# Enchant launcher

Run `enchant/build` from the repository root, then `bin/cloncher-ec`.
On Wayland the launcher uses the native display when built. `--native` requires
it; `--gtk` selects the older picker (including file previews). No daemon or
installation is needed. The compiled picker in `target/enchant/` is the
default. `--interpreted` runs the same picker with `ec run`, as does editing
an Enchant module without rebuilding. `enchant/build-display` alone builds
the adapter without requiring a working Enchant compiler.

The display build needs a C compiler, pkg-config, wayland-scanner,
wayland-protocols, wayland-client, xkbcommon, Pango/Cairo and json-c. Use
JetBrainsMono Nerd Font for the icon glyphs.

`display_main.ec` is the entry point. Enchant owns search, navigation, shortcut
allocation, hit testing, layout and theme. `host/display.c` maps drawing commands
to Wayland SHM buffers and reports input. It uses logical coordinates for layout
and clicks, and physical pixels for rendering. The transparent margin on the
launcher's output catches outside clicks. The GTK picker still handles `secret`
and `dmenu` separately. Timer overlays and parallel discovery retain their own
helpers.

## Checks

- `enchant/test` runs the Enchant tests, strict verification, GTK checks and
  headless native rendering.
- `enchant/test-wayland` exercises the display under nested Niri at 1.5× and
  2×, including outside dismissal. It requires Xvfb, xdotool and Niri.

The incremental matcher keeps a cursor for each surviving word and initials
match, including rows below the 80-result cutoff. `matching_test.ec` compares
each edit with a fresh exhaustive ranking. To check the integer part of the
gap penalty independently, pass these arguments to `ec mcp`'s `verify` tool:

```json
{
  "mode": "watch",
  "file": "enchant/matching.ec",
  "fn": "gap-cost",
  "after": "(ns matching) (defn gap-cost [distance] (if (< distance 7) (- -1 distance) -8))"
}
```

Look for `equivalence: replayed` and `i32-rewrite: derived` in `checks`.
The function has no inline postcondition, so the overall status is
`no-contract`, not a contract proof. Changing `-8` to `-9` in this proposal
should refute equivalence at `distance = 7`. Neither proposal edits the file.

To render a logical-resolution PNG without opening a window:

```sh
export CLONCHER_ROOT="$PWD" CLONCHER_CONFIG="$PWD/resources/cloncher/default.edn"
CLONCHER_WINDOW=1 target/enchant/display --png target/enchant/menu.png \
  ec run -I enchant enchant/display_main.ec
```

Replace `--png target/enchant/menu.png` with `--benchmark` to submit one
noninteractive Wayland frame and print the monotonic timestamp in nanoseconds.
This measures submission, not display scanout. To test the same picker with
compiled logic, build `ec build -I enchant -o target/enchant/display-main
enchant/display_main.ec` and replace the `ec run …` invocation with
`target/enchant/display-main`.
