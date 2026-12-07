# ADR-0020: Flat Repository Layout (flake at the root)

**Date**: 2026-12-07
**Status**: Accepted

## Context

The repository's layout dates from when the checkout *was* `$HOME`: a
top-level `.config/` mirrored `~/.config`, and a whitelist-everything
`.gitignore` (`*`, then `!.config/**`, ...) kept the rest of the home
directory out of git. That is no longer how the system works. The
checkout lives at `~/workspace/dotfiles`, and everything that reaches
`$HOME` is deployed by home-manager through the single NixOS flake
(ADR-0016).

The leftovers cost clarity:

- `.config/` no longer corresponds to anything on disk. It is a hidden
  folder holding the whole project.
- Raw app configs sit four levels deep
  (`.config/home-manager/configs/<app>`). The stated reason, "a flake
  cannot reference files outside its own root", stopped being relevant:
  the flake already imports `../home-manager/home.nix`, and a flake in a
  git repo sees the whole repo.
- Several tracked configs (mpv, swappy, wlogout, flashfocus,
  `pavolume`) were never deployed, so nothing connected them to the
  system.
- `.gitignore` and three nested `.gitignore` files maintain a whitelist
  for a home directory that is not there.

## Decision

Make the repository root the flake root and give each top-level
directory a single meaning:

```
flake.nix  flake.lock   # the one activation path (ADR-0016)
nixos/                  # system configuration (NixOS modules)
home/                   # home-manager modules (Nix code)
config/<app>/           # raw files, deployed to ~/.config/<app>
bin/                    # scripts, deployed to ~/.local/bin
docs/
```

Rules:

- `config/<x>` is deployed to `~/.config/<x>` (via `xdg.configFile`).
- `home/` and `nixos/` hold Nix only, never raw app config. The one
  exception is text that Nix inlines into a generated file (e.g.
  `home/zshrc`, read into the zsh init), which sits next to the module
  that consumes it.
- Anything tracked in the repo must be deployed by the flake, or be
  documentation. Files that are not yet deployed get a follow-up entry
  in `docs/REMAINING_TASKS.md`, not a silent place in the tree.
- `.gitignore` is a plain ignore list.

The activation command becomes
`sudo nixos-rebuild switch --flake .#localhost-nixos --impure`
(still wrapped by `nixos-switch`).

## Consequences

- Paths in docs, ADRs and scripts that mention `.config/nixos` and
  `.config/home-manager` become stale. Active documents are updated;
  archived proposals and superseded ADRs keep their original paths as
  historical records.
- `git mv` keeps history for the moved files, but `git log` of a moved
  file needs `--follow`.
- Another machine that wants the old "repo is `$HOME`" model would need
  its own arrangement; none exists today.
- Supersedes the path assumptions in ADR-0010 and ADR-0016; their
  decisions (flakes, one activation path) are unchanged.
