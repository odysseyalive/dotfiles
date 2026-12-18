# INC-2026-12-17-gz302-external-monitor-black

**Status:** active
**Tags:** [gz302, rog-flow-z13, amdgpu, radeon-8060s, dcn35, hyprland, aquamarine, dpms, external-monitor, displayport, hdmi, clamshell, lid, samsung-s34j55x, ~/.config/hypr/monitors.lua, ~/.local/bin/yadrlite-monitor-wake, workstation/omarchy-latest]
**Related:** [INC-2026-08-17-omarchy4-conf-to-lua-migration, INC-2026-12-14-gz302-speakers-hw-master-low]

## What Happened

On the ASUS ROG Flow Z13 (GZ302EA, Radeon 8060S, kernel 7.3.6-17-omarchy,
Hyprland 0.57.2, aquamarine 0.16.0), the Samsung S34J55x ultrawide showed the
input banner and then stayed black, over USB-C DisplayPort (either port) and
HDMI. The user asked: "can you figure out why the display port isn't sending
information to my monitor?" Hyprland reported the monitor on at
3440x1440@74.98 with a correct framebuffer (a grim screenshot of DP-1 showed
the wallpaper), the connector link status was Good, and the kernel logged no
errors. The kernel text console (Ctrl+Alt+F2) did show on the Samsung, so the
cable, adapter and monitor were fine.

## Timeline

| Time (PST) | Event |
|------------|-------|
| 2026-12-17 afternoon | Black over DP and HDMI. A 50 Hz rule for HDMI (`3440x1440@49.99`) had been bound to the monitor's description, so it was forced over DP too, where no 50 Hz mode exists. Rebound to `HDMI-A-1`, with DP at 74.98: still black |
| 17:22 | Another session added `AQ_NO_MODIFIERS=1` in `~/.config/uwsm/env.d/40-external-monitor`; `AQ_NO_ATOMIC=1` was added after it. Neither helped |
| ~18:30 | `hyprctl dispatch 'hl.dsp.dpms({ action = "off" })'`, 3 s, then `on` (every display). The user said nothing and the session was compacted, so this was logged as "no change" |
| 20:23 | User ran `amdgpu.sg_display=0` (`/etc/cmdline.d/amdgpu-display.conf`); every boot after it was black. Undone later that evening |
| ~20:26 | User reported the Samsung working at 75 Hz, with no restart, replug or suspend in the log since 17:31 |
| 20:36–20:50 | Two reboots were black. `unset AQ_SPLASH_ADOPT` didn't help. Neither did power-cycling the monitor |
| 20:52 | All-display DPMS off/on run again: the Samsung showed the desktop at once. That was the earlier fix |
| 21:05 | A Lua `hl.timer` wake on `hyprland.start`/`monitor.added` never fired at login. The `monitor.removed` wake on lid close ran, but it didn't help |
| 21:16 | Rewritten as `~/.local/bin/yadrlite-monitor-wake` (its own process; turns the panel on first when the lid is closed). Tested with the panel off: the Samsung came back |
| 21:20 | Reboot: the wake ran at login (logged in `journalctl -t yadrlite-monitor-wake`) and the user confirmed "that worked!" |
| 22:28 | Reboot without `AQ_NO_ATOMIC`/`AQ_NO_MODIFIERS`: two wakes ran at login, the repeats were skipped, and the user confirmed "this works" |

## Root Cause

Unknown at the driver level. The working fix shows that the external monitor
only gets a picture once **every display, the eDP panel included**, goes
DPMS off and comes back on together. DPMS on the external output alone, a mode
change, a monitor power cycle, or an off/on with the panel already disabled
(clamshell) did not help. A likely candidate, unconfirmed, is eDP Panel
Self Refresh / Replay on DCN 3.5 holding up the external pipe until the panel
wakes. `amdgpu.dcdebugmask` was not tried.

## Contributing Factors (Swiss Cheese Layers)

1. **Software reports success** — Hyprland, the kernel and the framebuffer all
   looked healthy, so the fault was invisible to every check except the user's
   eyes.
2. **Unconfirmed test read as a failure** — the first all-display DPMS cycle
   worked, but the user never answered and it was logged as "no change". The
   next three hours went to kernel parameters, firmware and reboots.
3. **Omarchy reloads Hyprland early in a session** — a reload drops pending
   `hl.timer` callbacks, so a timer-based wake set at `hyprland.start` never
   ran. An external process (`hl.exec_cmd`) survives the reload.
4. **Clamshell disables eDP** — with the lid closed, a DPMS cycle covers only
   the external output, which is the case that doesn't work.
5. **Description-bound mode rule** — the HDMI-only 50 Hz mode, bound by
   description, broke DP before any of this was visible.

## Resolution

- `~/.local/bin/yadrlite-monitor-wake [delay] [reason]`: it exits when no
  external output is enabled. Otherwise it turns the eDP panel on if it's
  disabled, runs DPMS off for 2 s and back on for every display, then hands
  the panel back with `omarchy-hyprland-monitor-clamshell`. It takes a flock,
  skips if a wake finished under 5 s ago, and logs each step under the tag
  `yadrlite-monitor-wake`.
- `~/.config/hypr/monitors.lua`: `hyprland.start` runs the wake once, at 15 s
  (until 2026-12-18 also at 6 s), and `monitor.added` (non-eDP) runs it at 3 s,
  except in the first 14 s of a session, which the login pass covers. The user
  asked for a single blink at login, the later one. The Samsung, matched by
  description, runs at `highres` and scale 1.25. Hyprland turns 1.2 into
  1.25, because it only accepts a scale that divides 3440x1440 evenly.
- `workstation/omarchy-latest`: installs both, the wake gated with
  `omarchy-hw-asus-rog && omarchy-hw-match "GZ302"`. Running it twice was
  checked and writes no second copy.
- Removed: `amdgpu.sg_display=0`. `AQ_NO_ATOMIC`/`AQ_NO_MODIFIERS` were moved to
  `~/.local/state/yadrlite-backup/40-external-monitor.2026-12-17`.
- Confirmed at login without those two variables (22:28).
- **Open:** HDMI wasn't re-tested with the wake. Powering on with
  the keyboard cover closed doesn't work, which looks like firmware: the
  GZ302's `asus-armoury` attributes have no lid option.

## Lessons Learned

- When a test gets no reply, ask for its result before moving on. Don't log
  it as a failure.
- On this machine, "Hyprland says the monitor is on" means nothing. The user
  has to look at the screen.
- Hyprland Lua `hl.timer` callbacks don't survive a config reload. Use
  `hl.exec_cmd` with an external script for anything delayed at startup.

## Prevention

- Keep the GZ302 wake block in `omarchy-latest`. If a kernel, Mesa, DMUB
  firmware or aquamarine update fixes the underlying bug, the wake becomes a
  harmless blink. Check `journalctl -t yadrlite-monitor-wake` before blaming
  the monitor.
- Bind mode rules to a connector whenever the mode is only valid on one port.
