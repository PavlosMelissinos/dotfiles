# Remaining Tasks

Files tracked in the repo but not deployed by the flake (ADR-0020). The
older Fedora/Guix-era handoff list (log cleanup, PATH tuning, shell
startup) was dropped on 2026-12-07 as obsolete after the NixOS move;
see git history if needed.

These files moved into the flat layout untouched. Each needs a decision
before it gets wired up through home-manager (`xdg.configFile` for
`config/<app>`, `home.file` for `bin/`):

- **mpv** (`config/mpv/`): review and renew the config
  (`mpv.conf`, the two input maps, `scripts/autosub.lua`), then deploy
  as `xdg.configFile."mpv"`. mpv is already installed.
- **U2F / security keys** (`bin/u2f-*.sh`): bring hardware keys back on
  NixOS (`security.pam.u2f`, key mappings; see ADR-0004) and
  review or rewrite the three test scripts as part of that. CLAUDE.md's
  U2F section still describes the Fedora-era `/etc/u2f_mappings`.
- **flashfocus** (`config/flashfocus/`): not installed, and the sway
  `exec` lines are commented out (`config/sway/config`, "TODO(xdg)").
  Package it and re-enable, or delete the config.
- **swaylock** (`config/swaylock/config`): `swaylock -f` is used by sway
  but its config is not deployed; the `programs.swaylock` block in
  `home/default.nix` is commented out.
