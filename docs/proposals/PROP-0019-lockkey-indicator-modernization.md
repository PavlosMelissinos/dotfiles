---
title: "Fix and Modernize the Caps/Num Lock Indicator"
date: 2026-10-14
status: Accepted
category: Sway
---

# PROP-0019: Fix and Modernize the Caps/Num Lock Indicator

## Context

The waybar `custom/lockkeys` module was broken. It ran
`.config/home-manager/configs/waybar/lockkeys.sh`, which read:

```sh
capslock_active=`cat /sys/class/leds/input3::capslock/brightness`
numlock_active=`cat /sys/class/leds/input3::numlock/brightness`
```

`input3::*` didn't exist — the kernel renumbers `/sys/class/leds/inputN`
across boots and hotplugs. Every `cat` failed silently, both variables ended
up empty, and the comparison logic (empty != `"0"`) made the module show an
incorrect/stuck state regardless of reality. The script also had a quoting
bug (`"$tooltip"`/`"$class"` inside single quotes, emitted as literal text,
and neither variable was ever defined) and printed nothing when both locks
were off, leaving stale bar output.

A second, more fundamental fact emerged during implementation and now drives
every design decision below: **each physical keyboard's lock-key LED is
independent.** Sway's default `seat * keyboard_grouping smart` only syncs the
*active layout* across keyboards sharing a keymap — it does not sync lock
state. On a machine with three keyboards (built-in, an ITE-controller
keyboard, and an external USB keyboard), pressing Caps/Num/Scroll Lock on one
keyboard does not update the others' hardware LEDs at all. This was
confirmed live: with no key pressed, the external keyboard reported
`numlock=1` while the other two reported `0`, simultaneously. Any design that
watches (or writes to) a single keyboard device will therefore miss every
lock-key press made on a different one.

Beyond fixing the bug, a modern, GNOME/KDE-style on-screen pop-up on toggle
was wanted — SwayOSD provides this and needs no NixOS-level changes (its
libinput backend isn't required; sway can report key presses itself via
`bindsym --release`). See also PROP-0003 (Sway Configuration Improvements),
which already listed SwayOSD as a proposed wob replacement for
volume/brightness; this proposal only uses SwayOSD for lock-key pop-ups and
leaves the existing wob volume/brightness pipe untouched.

## Proposal

### Bar indicator (home-manager only)

**`.config/home-manager/configs/waybar/lockkeys.sh`** — rewritten, not just
patched: glob across every `/sys/class/leds/input*::{caps,num,scroll}lock`
path and show a lock as "on" if **any** keyboard reports it on. This fixes
the original bug class (no hardcoded device index — immune to renumbering)
and the multi-keyboard-independence problem (no single device to miss
presses on). Outputs Pango markup directly (`<span alpha='...'>`) so each
segment dims at ~40% opacity when unlocked and shows full opacity when
locked, without needing GTK pseudo-classes.

**`.config/home-manager/configs/waybar/config`** — `custom/lockkeys` stays a
polling module (`interval: 1`) pointed at the rewritten script; no
`keyboard-state` native module is used (see Alternatives Considered).

**`.config/home-manager/configs/waybar/style.css`** — `#custom-lockkeys`
selector only; no per-label CSS rules needed since opacity is inline Pango
markup from the script.

### SwayOSD pop-ups (home-manager only)

**`.config/home-manager/home.nix`** — `services.swayosd.enable = true;` —
the home-manager module runs `swayosd-server` as a user service under
`graphical-session.target`, the same pattern already used for mako.

**`.config/home-manager/configs/sway/config`**:
```
bindsym --release Caps_Lock exec swayosd-client --caps-lock
bindsym --release Num_Lock exec swayosd-client --num-lock
bindsym --release Scroll_Lock exec swayosd-client --scroll-lock
```
Deliberately generic — no `--input-device` scoping and no `-led` pinning
(see Alternatives Considered for why a more "precise" version was tried and
reverted). `swayosd-client`'s own device auto-pick can occasionally show a
different keyboard's LED than the one just pressed; that imprecision is
accepted in exchange for a pop-up firing on *any* keyboard, including ones
not enumerated anywhere in this config.

wob (volume/brightness OSD) is left as-is.

## Tasks

- [x] Rewrite `lockkeys.sh` to glob + OR-aggregate across all keyboards
- [x] Wire `custom/lockkeys` (not `keyboard-state`) into waybar config/CSS
- [x] Add `services.swayosd.enable = true;` to `home.nix`
- [x] Add generic Caps/Num/Scroll Lock `swayosd-client` bindings
- [x] `home-manager switch --flake .`, `swaymsg reload`
- [ ] Verify per the steps below (interactive — needs physical key presses)

## Verification

No reboot needed:

1. `home-manager switch --flake .`, then `swaymsg reload` (waybar runs via
   `bar { swaybar_command waybar }`, not a systemd unit, so reload restarts
   it).
2. `bash ~/.config/waybar/lockkeys.sh | python3 -m json.tool` — valid JSON,
   `class` reflects current state.
3. Toggle Caps/Num/Scroll Lock on **each** of the three keyboards in turn;
   confirm the bar updates for all of them, not just one.
4. `pgrep -fa 'waybar.*lockkeys'` only ever shows the current poll, never a
   stuck/hung process.
5. `systemctl --user status swayosd`; press each lock key on each keyboard
   and confirm a pop-up appears every time (`journalctl --user -u swayosd -f`
   while testing if one doesn't show).

## Consequences

**Positive:**
- Fixes a module that was silently wrong regardless of actual lock state.
- No longer depends on a hardcoded, boot-unstable device number — survives
  `/sys/class/leds` renumbering by construction (glob, not an index).
- Correct across all keyboards on this machine, not just one.
- Adds a modern visual toggle indicator matching other modern DEs.

**Negative:**
- Back to polling (`interval: 1`) rather than event-driven, since the
  OR-aggregating logic needs a custom script (see Alternatives Considered).
- SwayOSD's pop-up can show a different keyboard's LED than the one just
  pressed, since its bindings are deliberately generic.
- Num Lock is forced on at startup (`xkb_numlock enable`), so its indicator
  will normally read "on" — expected, not a new issue.

## Alternatives Considered

| Alternative | Reason Not Chosen |
|-------------|-------------------|
| Patch `lockkeys.sh`'s hardcoded `input3` to the current device number | Fixes the bug today but breaks again the next time the kernel renumbers input devices (exactly how it broke this time) |
| Waybar's built-in `keyboard-state` module (event-driven, no polling) | Only watches one `device-path`; with three independent keyboards this either picks a non-deterministic device (waybar's default) or one fixed device that misses every press made on the other two — tried and reverted once the multi-keyboard independence was confirmed live |
| SwayOSD bindings scoped per keyboard via `bindsym --input-device=...`, each reading that same device's own LED through a small resolver script | More precise in principle (no cross-device guessing) — but silently fires nothing on any keyboard not explicitly enumerated (a new one, or one used on a different machine), which is worse than imprecise feedback. Reverted in favor of generic bindings. |
| SwayOSD's libinput backend (system-level service) | Not needed — sway can report lock-key presses directly via `bindsym --release`, avoiding NixOS-level service/polkit/udev wiring |
| Custom notify-send/makoctl script listening to libinput/evdev events | Most code to write and maintain, no benefit over SwayOSD |
| Insert mode in the bar/OSD | Not a keyboard LED or kernel/evdev state — it's a per-application editing flag (e.g. Vim's `-- INSERT --`), so neither `keyboard-state` nor SwayOSD can represent it |

## Status History

| Date       | Status     | Notes |
|------------|------------|-------|
| 2026-10-14 | Proposed   | Initial plan: waybar's built-in `keyboard-state` module + SwayOSD pop-ups |
| 2026-11-02 | Accepted   | Implemented initial plan; extended scope to Scroll Lock |
| 2026-11-02 | Accepted   | Live testing found per-keyboard LED independence (see Context); replaced `keyboard-state` with a custom OR-aggregating script and simplified SwayOSD bindings to generic (see Alternatives Considered) |
