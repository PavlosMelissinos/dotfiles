# Runbook: opencode sessions missing

## Symptom

Opening `opencode` no longer shows your previous sessions — as if it were
a brand-new install, even though you've used it for a while.

## Cause

nixpkgs builds opencode with an `OPENCODE_CHANNEL` env var baked in at
build time, and opencode picks its sqlite session-db filename based on
that channel. Nixpkgs has, at different points, built opencode with
`OPENCODE_CHANNEL` set to `stable`, `prod`, or `latest` (see
[nixpkgs#558549](https://github.com/NixOS/nixpkgs/pull/558549)) — each
distinct value can map to a different db filename
(`opencode-stable.db` vs `opencode.db`). If the channel value changes
between home-manager generations, opencode silently opens a different,
empty database instead of erroring.

Your actual history isn't gone — check:
```bash
ls -la ~/.local/share/opencode/*.db*
```
The large, older file (by far the bigger of the two, if both exist) has
your real sessions.

## Fix

This repo pins the db explicitly in `home.sessionVariables`
(`.config/home-manager/home.nix`) so it no longer matters which channel
value a given nixpkgs revision bakes in:

```nix
OPENCODE_DB = "opencode-stable.db";
```

If sessions still don't show up after confirming this is set and applied
(`nixos-switch`), check for a **stale background service** — opencode runs
a persistent `opencode serve --service` daemon that the CLI/TUI talks to.
Environment variable changes only apply to newly-launched processes, so an
already-running daemon keeps using whatever db it started with:

```bash
pgrep -af 'opencode.*serve --service'
kill <pid>          # it will respawn on next opencode invocation
```

Then open a **new terminal** (an existing shell may predate the
`OPENCODE_DB` change reaching `/etc/profiles/.../etc/profile.d/hm-session-vars.sh`)
and run `opencode` again.

## Verification

```bash
echo $OPENCODE_DB        # opencode-stable.db, in a fresh shell
```
Open opencode — old sessions should be visible. Confirm the legacy db's
mtime is advancing (`ls -la ~/.local/share/opencode/opencode-stable.db`)
and the other db file isn't growing.

## If this breaks again

If a future nixpkgs revision changes `OPENCODE_CHANNEL` to something new
and your actual data file has a different name than `opencode-stable.db`,
update the `OPENCODE_DB` value in `home.nix` to match whichever file
actually holds your session history, rather than removing the pin.
