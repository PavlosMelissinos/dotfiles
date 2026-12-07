# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with
code in this repository.

## Project Overview

This is a personal dotfiles repository for a Linux desktop environment using
Sway (Wayland compositor), managed through home-manager (Nix) and traditional
configuration files. The system is configured for development work with Emacs,
terminal applications, and various GUI tools.

## Package Management & Configuration

### home-manager (Nix Flakes) - SOLE PACKAGE MANAGER
- **Configuration**: the `home/` modules (`home/default.nix` imports the
  topic files: `packages.nix`, `shell.nix`, `desktop.nix`, ...) declare
  packages and services, but have no flake of their own — they are
  imported by the flake at the repo root (`flake.nix`), which is the
  **only** activation path. Layout: see [ADR-0020](docs/architecture/adr/0020-flat-repo-layout.md)
  and "Repository Layout" below. See
  [ADR-0016](docs/architecture/adr/0016-single-home-manager-activation-path.md):
  a standalone `home-manager/flake.nix` used to exist and could be
  applied without sudo, but its independently-pinned nixpkgs silently drifted
  from the NixOS flake's, which is what broke Beeper (stale package served
  from `$PATH` with no error). It was removed for that reason.
- **Apply changes**: run `nixos-switch` (a wrapper script installed by
  `home/packages.nix`). It resolves the dotfiles checkout at runtime (positional
  argument, current directory, `DOTFILES_DIR`, or the existing
  `~/.config/dotfiles` pointer), records that location at
  `~/.config/dotfiles`, then runs
  `sudo nixos-rebuild switch --flake "$repo#localhost-nixos" --impure`.
  The raw command still works but does not refresh the pointer.
  `--impure` is required because `hardware-configuration.nix` is
  gitignored and located via runtime filesystem probing (see
  `nixos/README-HARDWARE-CONFIG.md`), which pure flake evaluation
  can't see. **Requires sudo for every change** — this is the deliberate
  tradeoff ADR-0016 makes in exchange for a single nixpkgs pin.
- **Manages 95+ packages**: ALL development tools, desktop applications,
  Wayland environment, system libraries
- **No nixGL**: NixOS provides the graphics stack directly; nixGL was removed
  after the migration from Fedora (see ADR-0012)
- Integrated configuration management for git, zsh, emacs, firefox
- Allows unfree packages (claude-code, spotify, steam, viber)
- **Complete package management solution - use for ALL package installations**

### Guix (COMPLETELY ELIMINATED)
- **Status**: Fully removed as of 2025-08-06
- All packages, profiles, and system directories removed
- Environment variables cleaned from shell configuration
- Daemon stopped and disabled permanently
- **Result**: Clean home-manager-only package management achieved

## Repository Layout

Defined by [ADR-0020](docs/architecture/adr/0020-flat-repo-layout.md). The
repo is no longer a `$HOME` overlay; everything reaches `$HOME` through
home-manager.

```
flake.nix flake.lock   # root of the single activation path
nixos/                 # NixOS system modules (configuration.nix, ...)
home/                  # home-manager modules (Nix code only)
config/<app>/          # raw files, deployed to ~/.config/<app>
bin/                   # scripts (not all deployed yet)
docs/                  # ADRs, runbooks, proposals
```

Adding a raw config: put it in `config/<app>/` and deploy it with
`xdg.configFile` in the matching `home/` module. Anything tracked but not
deployed must have an entry in `docs/REMAINING_TASKS.md`.

## Key Configuration Files

### Window Manager & Desktop
- **Sway config**: `config/sway/config` - Wayland compositor configuration
- **Waybar**: `config/waybar/` - Window manager bar configuration
- **Wofi**: `config/wofi/` - Application launcher (dmenu replacement)
- **Swaylock**: used by sway (`swaylock -f`). `config/swaylock/config` is
  not deployed yet (see `docs/REMAINING_TASKS.md`). The old "unlock
  issues" belonged to the ThinkPad/Fedora install, not this machine.

### Development Environment
- **Emacs**: `config/emacs/init.el` - Main editor configuration
  - Uses XDG directories for cache/data/state
  - Package management through MELPA/GNU ELPA
- **Terminal**: foot (`$term` in the sway config). Note `foot -t` sets
  `$TERM`; the window title flag is `-T`.
- **Shell**: Zsh with custom configuration
- **Claude Code**: managed via `home/claude-code.nix`
  (`configDir = ~/.config/claude`, see
  [ADR-0013](docs/architecture/adr/0013-claude-code-xdg-config.md)).
  `config/claude/settings.json` (and future `agents/`, `commands/`,
  `skills/`, etc.) deploy as **writable** files, so `/config`, `/model`,
  and plugins work normally. Run `claude-config-capture` to pull an
  approved live change back into the repo (`git diff` it, then commit);
  `claude-config-check` reports drift without changing anything. Runtime
  state (credentials, history, transcripts, auto-memory) lives alongside it
  in `~/.config/claude/` but is never touched by this mechanism.

## Common Development Commands

### System Management
```bash
# Apply home-manager + system configuration (sole activation path)
# Also records the checkout location at ~/.config/dotfiles.
nixos-switch
# equivalent to, from inside the checkout:
sudo nixos-rebuild switch --flake "$PWD#localhost-nixos" --impure

# System package updates (DNF for base system only)
sudo dnf update

# Reload Sway configuration
swaymsg reload

# Update flake inputs (like package updates in traditional package managers)
cd ~/workspace/dotfiles && nix flake update
```

### Package Management (Flakes)
```bash
cd ~/workspace/dotfiles

# 1. Edit home/packages.nix to add/remove packages
# 2. Apply configuration
nixos-switch   # see ADR-0016; sudo required every time

# 3. Update packages (updates flake.lock)
nix flake update

# 4. Pin specific inputs if needed
nix flake lock --update-input nixpkgs
nix flake lock --update-input nixpkgs-unstable
```

## Authentication & Security

### U2F Hardware Keys
- Configured for GDM and sudo (swaylock disabled due to unlock issues)
- Key mappings stored in `/etc/u2f_mappings`
- Supports multiple hardware keys
- Used with GitHub, GitLab, Porkbun, Namecheap, and Bitwarden

## Hardware Acceleration & Graphics

NixOS provides the graphics stack (Mesa, VAAPI) directly. nixGL was previously
used on Fedora to bridge Nix-built GUI applications to the host graphics
drivers. It was removed after the migration to NixOS. See
[ADR-0012](docs/architecture/adr/0012-native-viber-and-nixgl-removal.md).

### Application-Specific Solutions

#### Viber (Messaging)
- **Approach**: native `pkgs.viber` package from nixpkgs
- **Font rendering**: provided by the package (no font isolation issues)
- **Link handling**: standard xdg-open via the package's desktop entry
- **Graphics**: NixOS Mesa stack directly (no nixGL wrapper)
- **Icon management**: official icon shipped by the package
- **Desktop integration**: package-provided .desktop file and MIME handler
- **Font workaround**: a Viber-scoped fontconfig rejects Noto Color Emoji,
  which breaks spacing in Viber's QtWebEngine UI (see ADR-0012)
- **Rendering**: runs via XWayland (`QT_QPA_PLATFORM=xcb`)
- **Repository cleanliness**: no binary files or AppImage in git
- **Location**: declared in `home/packages.nix`

## Architecture Notes

### XDG Directory Compliance
- Emacs configured to use XDG directories instead of cluttering home
- Cache: `$XDG_CACHE_HOME/emacs/`
- Data: `$XDG_DATA_HOME/emacs/`
- State: `$XDG_STATE_HOME/emacs/`

### Wayland-First Environment
- Sway as the main compositor
- Firefox and other applications configured for Wayland
- Uses waybar, wofi, mako for desktop environment components

### Known Issues & Workarounds
- Coming back from sleep sometimes left the display dead (nouveau GSP
  fault on the RTX 4070). Addressed by the NVIDIA open modules, see
  ADR-0019 and `docs/runbooks/black-screen-after-resume.md`
- Firefox-wayland crashes when reloading sway/returning from sleep
- Waybar occasionally disappears (restart with `nohup waybar &`)
- Some applications don't respect XDG directories (Thunderbird, Viber,
  ssh, gnupg); most others are relocated via env vars, see ADR-0018
- Apps (Viber, GNOME/GTK apps) wrongly report "no internet" after a Wi-Fi
  drop even though the network works: NetworkManager's connectivity check
  got stuck on a stale guess. Fixed generally by enabling
  `networking.networkmanager.settings.connectivity` in
  `nixos/configuration.nix`; `nmcli networking connectivity check`
  forces an immediate recheck if it recurs.
- Same "no internet" symptom while the work VPN is connected has a different
  cause: DNS stalls ~13s per lookup because the tunnel doesn't replace the
  dead Wi-Fi-supplied resolvers. See ADR-0014.

## Documentation Structure (Diataxis)

This repo's `docs/` follows [Diataxis](https://diataxis.fr): documentation
is split by what the reader is trying to do, not by topic. Search these
before re-diagnosing something from scratch or re-deriving a decision that
was already made:

- **Explanation** — *why* a system is built the way it is.
  `docs/architecture/adr/` (indexed in its `README.md`). Read when you need
  the reasoning behind a design choice, or before proposing something that
  might contradict a past decision.
- **How-to / runbooks** — task-oriented recovery procedures for specific,
  previously-diagnosed operational failures. `docs/runbooks/` (indexed in
  its `README.md`). Read when something breaks that matches a known
  symptom; add a new one when you resolve a non-obvious failure that could
  plausibly recur.

Keep new material in the quadrant it belongs to rather than piling
everything into this file — `CLAUDE.md` is session-start context, not a
knowledge base; ADRs and runbooks are where depth belongs.

## Architecture Decisions & Process

### ADR Management
- **Location**: All Architecture Decision Records are stored in `docs/architecture/adr/`
- **Current ADRs**: See `docs/architecture/adr/README.md` for complete index
- **Example**: [ADR-001: Package Manager Consolidation](docs/architecture/adr/0001-package-manager-consolidation.md)

### For Future Claude Code Sessions

#### Planning & Decision Making
- **ALWAYS create new ADRs** for significant architectural changes during planning phases
- **Use TodoWrite tool** to track implementation progress for complex changes
- **Supersede existing ADRs** if requirements change or better approaches are identified
- **Reference existing ADRs** when making related decisions

#### Git Workflow
- **ALWAYS commit changes** - This is mandatory after completing any implementation work
- **Commit after each milestone** - don't batch commits across major implementation phases
- **Update CLAUDE.md** if user requests deviate from documented architecture
- **Include ADR updates** in commits when architectural decisions change
- **Use descriptive commit messages** that reference ADR numbers when applicable
- **Standard commit workflow**:
  1. Run `git status` and `git diff` to review changes
  2. Stage files with `git add <files>`
  3. Commit with proper message format (see commit message standards below)
  4. Verify with `git status` to ensure clean working tree

#### When to Update CLAUDE.md
- User requests significantly different approach than documented
- New recurring patterns emerge that future sessions should know
- Major architectural changes that affect session prompts
- Package management or tooling changes that impact workflow

#### Claude Code Sudo Command Execution Issues
**Problem**: Claude Code cannot execute sudo commands due to password/authentication requirements
- **Error Pattern**: Commands requiring sudo fail when executed directly via Bash tool
- **Root Cause**: Interactive password prompts cannot be handled in non-interactive sessions
- **User Feedback**: "Claude has issues running commands that require superuser privileges"

**Required Workflow**:
1. **Identify sudo commands needed** (e.g., `sudo dnf remove viber`, `sudo mount -o remount`)
2. **Tell user which commands to run** - provide exact command syntax
3. **Wait for user confirmation** that command completed successfully
4. **Verify completion** using non-sudo commands before proceeding
5. **Never attempt direct sudo execution** via Bash tool

**Commands That Require This Workflow**:
- Package management: `sudo dnf install/remove/update`
- System configuration: `sudo mount`, `sudo systemctl --system`
- File operations in system directories: `sudo cp`, `sudo mv`, `sudo rm`
- Network/hardware configuration requiring root privileges

**Note for Future Sessions**: Always ask user to execute sudo commands manually rather than attempting direct execution

#### Code Quality Standards
- **Line Length**: Follow [ADR-0005](docs/architecture/adr/0005-line-length-text-formatting-standards.md) - limit lines to 80 characters
- **Trailing Whitespace**: Follow [ADR-0006](docs/architecture/adr/0006-trailing-whitespace-policy.md) - remove all trailing whitespace
- **Git Commits**: Follow [ADR-0007](docs/architecture/adr/0007-git-commit-message-standards.md) - use imperative mood, 50/72 rule

#### Commit Message Format
Follow imperative mood with tool/component prefix:
```bash
git commit -m "[tool] Add feature X to improve Y

- Reference ADR-XXX if applicable
- Include rationale for architectural changes
- Explain why change was needed, not how
```

**Rules:**
- **REQUIRED PREFIX**: Start with `[tool]` where tool is the primary component
  (e.g. `[home-manager]`, `[sway]`, `[waybar]`, `[docs]`, `[git]`)
- Use imperative verb after prefix (Add, Fix, Update, Remove, Refactor)
- Limit subject to 50 characters, capitalize, no period
- Body explains "what" and "why", not "how"
- Reference ADRs when making architectural decisions
- Follow [ADR-0007](docs/architecture/adr/0007-git-commit-message-standards.md)
  for complete standards

**Common Prefixes:**
- `[home-manager]` - Package management, `home/` module changes
- `[sway]` - Window manager configuration
- `[docs]` - Documentation updates (CLAUDE.md, README, etc.)
- `[git]` - Git configuration and workflow changes

### Package Management Hierarchy (Current)
```
┌─ USER SPACE ────────────────────────────────────┐
│  home-manager/Nix (PRIMARY & ONLY)              │
│  ├─ Development Tools (rust, node, python...)   │
│  ├─ Desktop Environment (sway, waybar, mako...) │
│  ├─ Applications (firefox, vlc, steam...)       │
│  ├─ System Libraries (fonts, certificates...)   │
│  └─ Configuration Management (git, zsh, emacs)  │
└─────────────────────────────────────────────────┘
┌─ SYSTEM SPACE ──────────────────────────────────┐
│  DNF/RPM (System packages only)                 │
│  ├─ Kernel and drivers                          │
│  ├─ System services (systemd, etc.)             │
│  ├─ Core libraries (glibc, etc.)                │
│  └─ Hardware firmware                           │
└─────────────────────────────────────────────────┘
┌─ SANDBOXED ─────────────────────────────────────┐
│  Flatpak (ELIMINATED - 2025-07-27)              │
│  └─ No packages remaining                       │
└─────────────────────────────────────────────────┘
```

## File Monitoring

`.gitignore` is a plain ignore list (ADR-0020): everything is tracked
except the machine-specific `nixos/hardware-configuration.nix`, nix build
results (`result`), `nix-secret.conf` and Claude Code per-machine state.

## Collaboration Guidelines

- **Challenge and question**: Don't immediately agree or proceed with requests
  that seem suboptimal, unclear, or potentially problematic
- **Push back constructively**: If a proposed approach has issues, suggest
  better alternatives with clear reasoning
- **Think critically**: Consider edge cases, performance implications,
  maintainability, and best practices before implementing
- **Seek clarification**: Ask follow-up questions when requirements are
  ambiguous or could be interpreted multiple ways
- **Propose improvements**: Suggest better patterns, more robust solutions, or
  cleaner implementations when appropriate
- **Be a thoughtful collaborator**: Act as a good teammate who helps improve the
  overall quality and direction of the project
