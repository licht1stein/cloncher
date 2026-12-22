# Agent notes

## Enchant only

Write all code in Enchant, including tests, scripts, build tools, and helpers. Do not add code in any other language, even inline or in existing files.

## Logic-driven development

Use logic-driven development for every feature and bug fix:

- State the invariants, state-machine laws, and failure modes explicitly before writing or changing code.
- Keep core logic in pure Enchant modules (`*_logic.ec`, `matching.ec`, `scene.ec`, etc.) separated from Wayland/process side effects so laws are directly testable and verifiable.
- Verify every change with:
  - Unit tests (`ec run -I enchant enchant/*_test.ec`)
  - `ec check enchant` (0 errors)
  - `ec lint enchant` (0 findings)
  - `ec verify --deep --strict enchant` (0 witnesses, 0 base-warnings)
  - Live nested-Niri E2E verification for Wayland overlay/UI changes.
- Use `ec mcp` (`verify`, `inspect`, `change`, `repl`, `wand`) when available, and distinguish what formal checks prove from what runtime E2E tests demonstrate.

## Interactive development

- Run the pure-Enchant Surface + Wand dev studio with `ec run -I enchant enchant/studio.ec` (`http://127.0.0.1:4180`).
- Connect to live Wand feedback pins via `ec mcp` (`wand`) or watch for new comments with `ec run -I enchant enchant/wand_watch.ec`.
- Rebuild native binaries with `enchant/build` (or `ec build -I enchant -o target/enchant/<name> enchant/<name>_main.ec`).
