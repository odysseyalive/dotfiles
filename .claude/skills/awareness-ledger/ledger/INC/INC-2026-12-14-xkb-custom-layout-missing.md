# INC-2026-12-14-xkb-custom-layout-missing

**Status:** resolved
**Tags:** omarchy, hyprland, xkb, chinuk-wawa, workstation/omarchy-latest, ~/.config/hypr/input.lua, ~/.config/xkb/symbols/custom, install-scripts, asus-rog-flow-z13, gz302
**Related:** [INC-2026-08-17-omarchy4-conf-to-lua-migration]

## What Happened

On a freshly set up ASUS ROG Flow Z13 (GZ302), Hyprland showed a red bar:
`[Runtime Error] Invalid keyboard layout passed. ( rules: , model: , variant: , options: caps:swapescape,grp:alt_shift_toggle, layout: us,custom )`.
None of the keyboard settings applied, so Caps/Escape weren't swapped either.

## Timeline

| Time/Commit | Event |
|-------------|-------|
| 2e8a226 | `omarchy-latest` modernized for Omarchy 4: appends a `yadrlite: keyboard overrides` block to `input.lua` with a hard-coded `kb_layout = "us,custom"` |
| 2026-12-14 | Fresh Z13 setup runs `omarchy-latest`; chinuk-wawa-custom-keyboard never installed, so `~/.config/xkb/symbols/custom` doesn't exist |
| 2026-12-14 13:39 | Hyprland reports "Invalid keyboard layout passed" |
| 057636e | Fixed: layout and toggle added only when the symbols file exists, and the block is rewritten on every run |

## Root Cause

`workstation/omarchy-latest` always wrote `kb_layout = "us,custom"`, but the
`custom` layout is installed by a separate repo (chinuk-wawa-custom-keyboard)
into `~/.config/xkb/symbols/custom`. When any layout in the list is missing,
xkb rejects the whole keymap, not just that layout.

## Contributing Factors (Swiss Cheese Layers)

1. **Cross-repo dependency with no check** — the script assumed the second repo had already run.
2. **One-shot marker guard** — the block was only written when the `yadrlite: keyboard overrides` marker was absent, so re-running the script could never correct a bad block.
3. **All-or-nothing xkb** — a single missing layout also discards the options (`caps:swapescape`) the user still wanted.

## Resolution

Commit 057636e: `omarchy-latest` sets `kb_layout="us,custom"` and
`grp:alt_shift_toggle` only when `~/.config/xkb/symbols/custom` exists, and
otherwise uses `us` with `caps:swapescape` and logs the skip. The yadrlite
block (marker line through `})`) is deleted and rewritten on every run. On the
Z13 the block was applied live and `hyprctl reload` gave empty
`hyprctl configerrors`, with every physical keyboard on
`layout=us options=caps:swapescape`.

## Lessons Learned

> **"xkb rejects the whole keymap if any layout is missing"**

*— Captured 2026-12-14, source: conversation*

## Prevention

Any config `omarchy-latest` writes that names something installed elsewhere
(a layout, a font, a binary) is gated on that thing existing. Install-script
blocks are rewritten on every run, not just added once behind a marker. To get
the Chinuk Wawa layout on the Z13: install chinuk-wawa-custom-keyboard, then
re-run `omarchy-latest`.
