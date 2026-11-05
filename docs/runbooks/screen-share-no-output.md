# Runbook: Screen sharing fails ("no output found")

## Symptom

Sharing your screen in Teams (teams-for-linux) or any other app using the
PipeWire/portal path does nothing or aborts silently. The portal journal
shows:

```bash
journalctl --user -u xdg-desktop-portal-wlr --since "-1h" --no-pager
```

```
/bin/sh: line 1: rofi: command not found
/bin/sh: line 1: bemenu: command not found
/bin/sh: line 1: fuzzel: command not found
[ERROR] - wlroots: no output found
```

## Cause

With more than one active output, xdg-desktop-portal-wlr must run an
output chooser. With no `[screencast]` config it tries a built-in list
(slurp, wofi, rofi, bemenu, ...) through `/bin/sh`. The NixOS-generated
user unit has its own minimal `PATH` (coreutils, findutils, grep, sed,
systemd), so none of them are found and the share is aborted.

## Fix

`.config/nixos/configuration.nix` sets an absolute-path chooser:

```nix
xdg.portal.wlr.settings.screencast = {
  chooser_type = "simple";
  chooser_cmd = "${pkgs.slurp}/bin/slurp -f %o -or";
};
```

Apply and restart the portals:

```bash
nixos-switch
systemctl --user restart xdg-desktop-portal-wlr xdg-desktop-portal
```

When sharing, click the monitor you want in the slurp overlay.

## Verify

```bash
journalctl --user -u xdg-desktop-portal-wlr -f   # no "command not found"
```
