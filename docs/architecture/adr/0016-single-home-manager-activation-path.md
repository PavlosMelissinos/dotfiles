# ADR-0016: Single Home Manager Activation Path via NixOS Module

**Date**: 2026-11-03
**Status**: Accepted (file paths superseded by ADR-0020)

## Context

Beeper stopped launching entirely — no window, no error, exit code 0.
Diagnosis (`~/.config/BeeperTexts/logs/browser/browser-0.log`) showed the
running build, `beeper-4.2.808`, refusing to start:

> `Error: App is too old - current migration version 51 is higher than
> known migrations (42). Please update the app.`

The account database had been migrated server-side past what 4.2.808 could
read. A newer build already existed on disk, but wasn't the one `beeper`
resolved to on `$PATH`.

Root cause: two independent home-manager activation paths existed for the
same `home.nix`, each with its own nixpkgs pin:

| Profile | Path | beeper | claude-code | opencode |
|---|---|---|---|---|
| NixOS module (wins on `PATH`) | `/etc/profiles/per-user/pmelissinos/bin` | 4.2.808 | 2.1.223 | 1.15.10 |
| Standalone flake (`.config/home-manager/flake.nix`) | `~/.nix-profile/bin` | 4.3.73 | 2.1.283 | 1.18.31 |

`.config/home-manager/flake.nix` applied an overlay pulling `beeper`,
`claude-code`, and `opencode` from `nixpkgs-unstable` (needed because
these three move faster than the `nixos-26.05` stable channel can track).
`.config/nixos/flake.nix` had no equivalent overlay, so its build of the
same `home.nix` resolved those three packages from stable nixpkgs instead
— stale by design, not by accident, every time the two flakes' lockfiles
drifted apart.

`/etc/profiles/per-user/pmelissinos/bin` sits ahead of `~/.nix-profile/bin`
in `$PATH` (reinforced by home-manager's own generated
`hm-session-vars.sh`, which prepends the former), so the stale build always
won silently. Running `home-manager switch --flake .` from
`.config/home-manager/` — the workflow ADR-0010 and `CLAUDE.md` both
documented — updated `~/.nix-profile` and
`~/.local/state/nix/profiles/home-manager`, giving the appearance of
having applied a change, while `$PATH` kept using
whatever `nixos-rebuild switch` had last built. This is the same failure
class as commit `728ce72` ("stop native claude install shadowing Nix
build").

## Decision

The NixOS module (`.config/nixos/flake.nix`,
`nixosConfigurations.localhost-nixos`) is the sole home-manager activation
path. Concretely:

- Added a `nixpkgs-unstable` input and the `beeper`/`claude-code`/`opencode`
  overlay to `.config/nixos/flake.nix`, mirroring what the standalone flake
  already did, so there is exactly one place this overlay is declared.
- Deleted `.config/home-manager/flake.nix` and `flake.lock`.
  `home.nix`, `modules/`, and `configs/` are unchanged — they're imported
  by the NixOS flake via `homeModulesFor`.
- Removed the `home-manager` CLI package from
  `.config/nixos/configuration.nix`'s `environment.systemPackages` (it
  existed solely to run the now-deleted standalone flake).
- Removed the stale standalone-profile generations: `~/.nix-profile`,
  `~/.local/state/nix/profiles/{home-manager,profile}*`, and
  `~/.local/state/home-manager/`. Confirmed unreferenced by
  `/run/current-system` before deleting.
- Removed a related stale artifact found during cleanup: a hand-copied
  `~/.local/share/applications/beepertexts.desktop` (AppImage-era,
  `X-AppImage-Version=4.2.892`, predating Nix packaging) that shadowed the
  package-provided desktop entry in the same way `$PATH` was shadowed.

Applying any `home.nix` change now requires:

```bash
sudo nixos-rebuild switch --flake ~/workspace/dotfiles/.config/nixos#localhost-nixos --impure
```

`--impure` is required independently of this decision:
`configuration.nix` locates the gitignored, machine-specific
`hardware-configuration.nix` via runtime filesystem probing (see
`.config/nixos/README-HARDWARE-CONFIG.md`), which pure flake evaluation
can't see. A `nixos-switch` shell alias (`home.nix`) wraps the full command
so this doesn't need to be remembered.

## Consequences

### Positive
- No more silent version skew between "applied" and "active" — one
  nixpkgs pin, one activation path, one place the overlay is declared.
- `home-manager generations`/rollback now reflect exactly what's running;
  previously they could show a newer generation than what `$PATH` served.

### Negative
- **`sudo` is required for every home-manager change**, including pure
  dotfile/package edits that previously didn't touch system state. This
  was weighed explicitly against re-adding a standalone flake pinned via
  `inputs.follows` to the NixOS flake's inputs (avoiding drift while
  keeping sudo-less iteration) — rejected for now in favor of the simpler
  single-path model. Revisit if the `sudo`-per-edit friction becomes
  costly.
- `nix flake check` (and, by extension, `nixos-rebuild switch --flake`)
  need `--impure` because of the hardware-configuration.nix fallback —
  this predates this ADR but is now the only activation path, so it's
  no longer optional/avoidable for any config change.

### Out of scope
- `home-manager.useGlobalPkgs = true` combined with
  `nixpkgs.overlays`/`nixpkgs.config` set at the NixOS level currently
  emits a home-manager deprecation warning ("this will soon not be
  possible"). No replacement mechanism exists yet upstream for applying a
  package-specific overlay under `useGlobalPkgs`; revisit when
  home-manager ships one.
- opencode's own session-continuity break (nixpkgs renamed its
  `OPENCODE_CHANNEL` from `stable` to `latest`/`prod`, which changes which
  sqlite file it opens — see nixpkgs#558549) was fixed alongside this by
  pinning `OPENCODE_DB=opencode-stable.db` in `home.sessionVariables`.
  Unrelated to the activation-path decision itself, but surfaced by it.

## Supersedes

Supersedes the standalone-flake workflow described in
[ADR-0010](0010-home-manager-flakes-migration.md) ("Change from
`home-manager switch` to `home-manager switch --flake .`"). ADR-0010's
underlying decision (flakes over channels) stands; only the activation
entry point changes.
