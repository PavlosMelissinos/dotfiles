# Runbook: Beeper can't send images on Signal

## Symptom

Sending an image (or other attachment) in a Signal chat fails in Beeper.
Text messages and other networks (e.g. WhatsApp) keep working.

## Confirm

The failure is logged by the local Signal bridge:

```bash
grep -rIh 'upload attributes' ~/.config/BeeperTexts/logs | tail -3
```

Look for:

```
failed to convert attachment: failed to reupload media:
failed to decode upload attributes: unexpected response status 400
```

Signal's server is rejecting the bridge's media-upload request. The
bridge bundled in an older Beeper build no longer matches Signal's API.
It is not a filesystem, sandbox or XDG issue. (The recurring
`requiresDimensionInversion has failed` log line is unrelated noise.)

## Fix

Update Beeper. It comes from the `nixpkgs-unstable` overlay in
`.config/nixos/flake.nix`, so bump that input:

```bash
cd ~/workspace/dotfiles/.config/nixos
nix flake update nixpkgs-unstable
nixos-switch
```

This also moves the other overlay packages (`claude-code`, `opencode`,
`photocraft`). Then quit Beeper fully and relaunch (see
[Beeper won't launch](beeper-wont-launch.md) if a zombie process holds
the singleton lock).

Resolved this way on 2026-12-04: Beeper 4.3.209 -> 4.3.352.

## Verification

- `readlink -f $(command -v beeper)` shows the new version.
- Sending an image in a Signal chat succeeds.
- No new `upload attributes` lines appear in the logs.

## If it still fails

The bug is upstream in Beeper's Signal bridge. Report it to Beeper
(Settings -> Help -> Report a problem) with the log line above. Unlinking
and relinking Signal in Beeper is a possible temporary workaround.
