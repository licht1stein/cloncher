# Enchant launcher

## Interpreted benchmark

Run `ec run -I enchant enchant/bench.ec` from the checkout. This exercises
the picker with the bundled menu and deterministic sample rows, without
building anything or running a display adapter or desktop probes. Query
times include editing, ranking, shortcuts and scene construction. They do
not include interpreter startup, rasterization, Wayland submission or scanout.

`ec run -I enchant enchant/bench_search.ec` isolates two file queries
(1,500 paths), command history (1,000 entries) and eight picker edits
(400 candidates, including clearing and retyping). To measure compiled
logic, build the same entry point with `ec build -I enchant -o
target/bench-search enchant/bench_search.ec` and run `target/bench-search`.

Search preserves shortcut, network, window and live-action priorities.
Within otherwise equal groups, exact titles outrank title prefixes, then
fuzzy and metadata matches. Project names outrank parent-directory hits.
File history is scoped to one filesystem snapshot: a new query always
searches the full index, not just the preceding 80 results.

## File previews

Files and project file search show a right-hand pane in both Wayland
renderers. Ctrl+Page Up/Down pages through the first 60 lines. The Enchant
`file-sample` helper (`file_preview.ec`) runs in the asynchronous probe slot;
a late result for another path is ignored. It uses `file` for MIME detection,
`dd` for bounded no-follow reads, `iconv` for text, `zipinfo`/`bsdtar` for
archive listings (ZIP, TAR, 7z, DEB, etc.) and unextracted document previews
(EPUB, DOCX, XLSX, PPTX, ODT/ODS/ODP), `ffprobe` for audio metadata, `ffmpeg`
(Lanczos 236×252) for image/video thumbnails and `pdftoppm` for the first PDF
page. Symlinks show their target without following. Text samples stop at 64 KiB,
images at 64 MiB and archives at 128 MiB. No preview files are written. After
`enchant/build`, run `enchant/test-file-preview` and
`ec run -I enchant enchant/file_preview_test.ec`.

## Experimental Surface launcher

```sh
enchant/build-surface
bin/cloncher-ec --surface
enchant/test-surface
```

This opt-in path builds a single Enchant executable with plain `ec build`
(tested on `e1a95fe`). It doesn't build or load Cloncher's C display adapter.
The picker, scene and launcher run in-process. `overlay.ec` gives a transparent
layer-shell surface keyboard focus and catches outside clicks. Surface submits
the panel as a synchronized subsurface, scaled with `wp_viewporter`. Live rows
extend upwards without moving the search field. Surface schedules held keys
using the compositor's repeat rate and delay.

This is not yet a visual replacement for the default. The bitmap renderer
uses opaque rectangular bands and placeholder menu glyphs, and the keyboard helper
uses a US evdev layout. Scan progress is static. Desktop actions still use
their normal external tools. `--interpreted` does not select Surface: the
interpreter still cannot resolve `ec.wl/connect` on this compiler version.

`enchant/test-surface` uses Xvfb, Niri, xdotool and ImageMagick. Rebuild
after editing Enchant sources before running the test.

### Application icons

When the desktop catalog changes, the graphical launcher batches missing
artwork through `enchant/build-icons` (PyGObject, GTK 4 and GdkPixbuf).
A newly installed app is picked up on the next launch without a rebuild.
Run `enchant/build-icons` manually to refresh existing artwork after changing
icon themes. The generated 20px icons stay in `$XDG_CACHE_HOME/cloncher-ec/icons`
(default `~/.cache/cloncher-ec/icons`), outside the release archive. The
launcher reads only visible icons and uses the app initial for missing ones.
Surface reuses small Wayland buffers rather than painting each icon pixel
into the main framebuffer. Cached icons don't require starting GTK.

After `enchant/build`, run `enchant/test-search` for an isolated post-install
icon check and compiled search replays before and after the live status batch.
`enchant/dnd_test.ec` separately checks the toggle count law and picker behavior.

## Desktop launcher

Run `enchant/build` from the repository root, then `bin/cloncher-ec`.
On Wayland the launcher uses the native display when built. `--native` requires
it; `--gtk` selects the older picker. No daemon or
installation is needed. The compiled picker in `target/enchant/` is the
default. `--interpreted` runs the same picker with `ec run`, as does editing
an Enchant module without rebuilding. `enchant/build-display` alone builds
the adapter without requiring a working Enchant compiler.

The display build needs a C compiler, pkg-config, wayland-scanner,
wayland-protocols, wayland-client, xkbcommon, Pango/Cairo, FreeType,
fontconfig (`fc-match`) and json-c. Use JetBrainsMono Nerd Font for the
icon glyphs. Keep `display` and `display.so` together: the small executable
starts the worker before loading the renderer. Simple text uses the resolved
font directly; Pango handles shaping, overflow and missing glyphs.

`display_main.ec` is the entry point. Enchant owns search, navigation, shortcut
allocation, hit testing, layout and theme. `host/display.c` maps drawing commands
to Wayland SHM buffers and reports input. It uses logical coordinates for layout
and clicks, and physical pixels for rendering. The transparent margin on the
launcher's output catches outside clicks. The GTK picker still handles `secret`
and `dmenu` separately. Timer overlays and parallel discovery retain their own
helpers.

On a static root menu the first frame is immediately interactive. The
adapter runs one batch of read-only status probes after submitting it.
Enchant inserts live rows without changing the selected action. A partial
shortcut defers the update; an early search collects the same batch after
desktop discovery. No process or status snapshot is kept between opens.

To measure the hotkey path including the wrapper, run `bin/cloncher-ec
--benchmark`. Subtract the caller's `CLOCK_MONOTONIC` start (nanoseconds)
from the printed timestamp. This mode stops at the first menu commit without
taking keyboard focus. It excludes later status updates and scanout.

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
