# ADR-0017: Machine-local plugin keys in Claude Code settings

**Date**: 2026-11-05
**Status**: Accepted

## Context

[ADR-0013](0013-claude-code-xdg-config.md) tracks `settings.json` as a
whole file: deployed repo -> live, captured live -> repo. Plugins now
write their configuration into that same file (`pluginConfigs`). The
Langfuse observability plugin stores its public key there; the secret key
goes to `.credentials.json` and is already out of scope.

The public key must not reach git, but the rest of the plugin's options
(base URL, user ID, flags, state dir) must, or a new machine cannot
reproduce the setup. Whole-file tracking can't express that, and a key
sitting in live `settings.json` would also make every deploy look like an
"uncaptured edit".

## Decision

`modules/claude-code.nix` treats a fixed list of option names
(`claudeLocalOptionKeys`: `LANGFUSE_PUBLIC_KEY`, `LANGFUSE_SECRET_KEY`) as
machine-local:

- **Compare / hash / capture** run over a normalized `settings.json` with
  those keys removed (`jq`, `claudeSettingsStrip`). Keys in the live file
  never show as drift and are never captured into git.
- **Deploy** of a repo update over an existing live file re-applies the
  live file's machine-local keys (`claudeSettingsKeep`), so they survive.
- Every other file is compared byte for byte, as before.

The repo's `settings.json` holds all non-sensitive plugin options. On a
new machine: deploy, then run `/plugin configure` once to enter the keys.

To add another per-machine option, append its name to
`claudeLocalOptionKeys`.

## Consequences

- One-time warning on machines deployed before this change: the recorded
  hash was over the raw file, so `settings.json` looks uncaptured once.
  Run `claude-config-capture` to refresh it.
- Only `pluginConfigs.<plugin>.options.<name>` is filtered. A secret placed
  elsewhere in `settings.json` is still captured as-is.
- The state dir is an absolute path
  (`/home/pmelissinos/.local/state/claude/langfuse`) because the plugin
  rejects relative ones; it assumes the same username on every machine.
