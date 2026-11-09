# ADR-0018: XDG Enforcement for Non-Compliant Apps

**Date**: 2026-11-09
**Status**: Accepted (amends ADR-0003)

## Context

ADR-0003 adopted XDG compliance "when possible" but left several apps
writing into `~`. A survey of `~` found fixable cases (kube, azure, npm
cache, nuget, dotnet, terraform, wget, kodi, nix profile links), stale
leftovers, and apps that genuinely cannot be moved. Per-app variables were
also split between `home.sessionVariables` and `.zprofile`, the latter only
read by login shells, so graphical launches missed them. `.zprofile` also
exported `HISTFILE` (zsh history), which any bash child would write into.

## Decision

- Per-app relocation variables live in `home.sessionVariables`
  (`.config/home-manager/home.nix`), not `.zprofile`.
- Relocated: `KUBECONFIG`, `KUBECACHEDIR`, `AZURE_CONFIG_DIR`,
  `NPM_CONFIG_CACHE`, `NUGET_PACKAGES`, `DOTNET_CLI_HOME`,
  `CHECKPOINT_DISABLE=1` (terraform), `WGETRC` (hsts file in cache).
- Kodi has no config-file override; it is wrapped with `KODI_DATA`
  (`KODI_HOME`, tried earlier, is not a real variable). The wrapper bakes
  the default in because Kodi is launched from wofi/sway.
- Nix: `use-xdg-base-directories = true` moves `~/.nix-profile` and
  `~/.nix-defexpr` under XDG state.
- `HISTFILE`, `GUIX_PROFILE`, `ADOTDIR` dropped from `.zprofile`
  (zsh's history path is set by `programs.zsh.history.path`; Guix and
  antigen are gone).

### Deliberate exceptions

- `~/.ssh`: hardcoded by OpenSSH.
- `~/.gnupg`: `GNUPGHOME` would move the agent sockets away from
  `/run/user/1000/gnupg/S.gpg-agent.ssh`, silently breaking the SSH agent
  that `programs.gnupg.agent.enableSSHSupport` provides.
- `~/.mozilla/native-messaging-hosts`, `~/.thunderbird`, `~/.ViberPC`:
  hardcoded by the apps.
- `~/.aws/login`: hardcoded cache of `aws login`.
- `~/.dbus`, `~/.zshenv`: expected (zsh bootstrap for `ZDOTDIR`).

## Consequences

- One place to look for app-home variables, effective in all sessions.
- Existing data must be moved once after switching (kube, azure, kodi);
  caches (`.npm`, `.nuget`) are simply rebuilt.
- Remaining home clutter is a documented, finite list.
