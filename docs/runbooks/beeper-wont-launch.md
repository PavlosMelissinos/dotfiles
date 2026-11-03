# Runbook: Beeper won't launch

## Symptom

Running `beeper` (or launching it from wofi) does nothing — no window
appears, and the process exits with code 0. No error is printed anywhere.

This is a dead end by design: the nixpkgs wrapper does `exec >/dev/null`
before exec'ing the real binary, so stdout/stderr are thrown away. The only
diagnostics live in:

```
~/.config/BeeperTexts/logs/browser/browser-0.log
```

Always check the tail of that file first:

```bash
tail -40 ~/.config/BeeperTexts/logs/browser/browser-0.log
```

## Cause 1: stale build can't read the account schema

Look for:

```
Error: App is too old - current migration version N is higher than known
migrations (M). Please update the app.
```

The account database has been migrated server-side past what this build
understands. This means `beeper` on `$PATH` is older than it should be —
see [ADR-0016](../architecture/adr/0016-single-home-manager-activation-path.md)
for why a stale build can end up on `$PATH` without any error at
activation time.

**Fix:**
```bash
command -v beeper && readlink -f $(command -v beeper)   # confirm the version actually in use
nixos-switch                                             # re-apply; picks up the overlay's current beeper
```
If it's still too old after that, the overlay's `nixpkgs-unstable` pin
itself is behind upstream — update it:
```bash
cd ~/workspace/dotfiles/.config/nixos
nix flake lock --update-input nixpkgs-unstable
nixos-switch
```

## Cause 2: zombie process holding the singleton lock

Look for:

```
[AppStart] Quitting because another instance is running
```

A previous failed startup (including Cause 1 above) can leave the main
Electron process — and a `watchdog.mjs` process that respawns it — running
with no visible window, holding
`~/.config/BeeperTexts/SingletonLock`. Every later launch sees the lock,
assumes Beeper is already running, and silently exits.

**Fix (order matters — kill the watchdog first, or it just respawns
the main process):**
```bash
pgrep -af 'watchdog.mjs'          # find it
kill <watchdog-pid>
pkill -f 'beepertexts'            # the rest of the process tree
sleep 2 && pgrep -af beepertexts  # confirm empty

rm -f ~/.config/BeeperTexts/SingletonLock \
      ~/.config/BeeperTexts/SingletonCookie \
      ~/.config/BeeperTexts/SingletonSocket

beeper &
tail -30 ~/.config/BeeperTexts/logs/browser/browser-0.log   # confirm clean startup
```

## Verification

- `tail -20 ~/.config/BeeperTexts/logs/browser/browser-0.log` shows a
  version line followed by `createMainWindow()` / `shown window in N ms`,
  with no `App is too old` or `Quitting because another instance is
  running`.
- A `Beeper` window appears (`swaymsg -t get_tree | grep '"app_id": "Beeper"'`).
- Close and relaunch once more — it should reopen cleanly, proving no new
  zombie was left behind.
