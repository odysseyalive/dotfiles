# INC-2026-12-14-gz302-speakers-hw-master-low

**Status:** active
**Tags:** [speakers, gz302, rog-flow-z13, alc294, cs35l41, alsa, amixer, alsactl, alsa-restore, soft-mixer, wireplumber, pipewire, workstation/omarchy-latest, workstation/scripts/hw-probe]
**Related:** [INC-2026-11-17-mics-muted-overgained, INC-2026-08-18-audio-fidelity-regression]

## What Happened

On the ASUS ROG Flow Z13 (GZ302EA), the user asked: "is there a reason the
sound isn't working on the native external speaker?" The built-in speakers
sounded dead at normal volume, even though every software check passed.

## Timeline

| Time/Commit | Event |
|-------------|-------|
| 2026-12-14 16:05 | Boot. Both CS35L41 amps load spk-prot firmware (L/R calibrated, `CS35L41 Bound - SSID: 10431FB3`) and bind to the ALC294 codec |
| 2026-12-14 ~17:55 | Diagnosed. A test tone left the sink `RUNNING` with `hw_ptr` advancing and both amps' runtime PM `active`, yet the level was low. `amixer -c 1 sget Master` read 60/87 (-20.25 dB) |
| 2026-12-14 ~17:58 | `amixer -c 1 sset Master 100%`; a 3 s 440 Hz tone played and the user "heard it clearly" |
| 091cd16 | Repo fix: GZ302-gated block in `workstation/omarchy-latest` sets the ALC294 Master to 0 dB and runs `alsactl store`; `hw-probe` reports the ALC294 Master/Speaker levels |

## Root Cause

The ALC294 hardware **Master** sat at 60/87 (-20.25 dB). Two WirePlumber
drop-ins (`alsa-soft-mixer.conf` on `alsa_card.*`, `50-volume-limit.conf` on
`alsa_output.*`) set `api.alsa.soft-mixer = true`, so PipeWire does volume in
software and never moves the hardware mixer. The volume keys only changed the
software level (0.76). `/var/lib/alsa/asound.state` held `value 60` for Master,
and `alsa-restore.service` reloads that file at every boot (and saves at
shutdown).

The driver side was fine. The dmesg line
`ALC294: picked fixup  for PCI SSID 1043:1fb3` with a blank name only means the
kernel lacks `CONFIG_SND_DEBUG_VERBOSE`. A fixup was picked and the amps bound.
`SPKID: -19` (no speaker-ID GPIO) did not stop the firmware loading.

## Contributing Factors (Swiss Cheese Layers)

1. **Soft-mixer config** — written for the T490 path, it applies to every ALSA
   card, so a low hardware level on another machine is never corrected.
2. **Saved ALSA state** — the -20 dB value survives reboots through
   `alsa-restore`.
3. **Green software path** — sink unmuted and RUNNING, amps active and
   firmware loaded, Speaker 87/87, so nothing looked broken. Only the hardware
   Master readout showed it.
4. **No GZ302 audio coverage** — `omarchy-latest` had no GZ302 blocks, and
   `hw-probe` did not report output mixer levels.

## Resolution

- Live machine: hardware Master set to 87/87 (0 dB). It persists through
  `alsa-restore`'s `alsactl store` at a clean shutdown. A manual
  `sudo alsactl store` was offered, but it's not known whether it was run.
- `workstation/omarchy-latest` (091cd16): a block gated with
  `omarchy-hw-asus-rog && omarchy-hw-match "GZ302"` finds the card whose codec
  is ALC294, sets Master to 100% unmuted, and runs `sudo alsactl store`.
- `workstation/scripts/hw-probe` (091cd16): it reports the ALC294 Master and
  Speaker levels (tested: prints `Mono: Playback 87 [100%] [0.00dB] [on]`).
- **Open:** not yet confirmed that Master is still 0 dB after a reboot. The
  `omarchy-latest` block has not been run through a full install.

## Lessons Learned

> **"When the sink is RUNNING, the amps are active and the speakers still sound dead, read the hardware mixer in dB: with soft-mixer on, PipeWire never moves it."**

*— Captured 2026-12-14, source: conversation*

## Prevention

- Run `hw-probe` on new hardware. Its ALC294 section now shows a low hardware
  Master straight away.
- Any machine using the soft-mixer drop-ins needs its hardware output levels
  set once and stored with `alsactl store`. The same mechanism also failed to
  cap input gain on the T490 (INC-2026-11-17-mics-muted-overgained).
