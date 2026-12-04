{ config, lib, pkgs, nix-software-center, ... }:


let
  # Viber's QtWebEngine mis-renders spacing (especially digits) when Noto
  # Color Emoji is visible to fontconfig. Reject it for Viber only, keeping
  # emoji available elsewhere. See:
  # https://forums.linuxmint.com/viewtopic.php?t=449978
  viber-fontconfig = pkgs.writeText "viber-fontconfig.conf" ''
    <?xml version="1.0"?>
    <!DOCTYPE fontconfig SYSTEM "urn:fontconfig:fonts.dtd">
    <fontconfig>
      <include ignore_missing="yes">/etc/fonts/fonts.conf</include>
      <selectfont>
        <rejectfont>
          <pattern>
            <patelt name="family">
              <string>Noto Color Emoji</string>
            </patelt>
          </pattern>
        </rejectfont>
      </selectfont>
    </fontconfig>
  '';

  # Apply the Viber-specific fontconfig and make the desktop entry go
  # through the wrapper so the setting always takes effect.
  viber = pkgs.viber.overrideAttrs (old: {
    postFixup = (old.postFixup or "") + ''
      wrapProgram $out/bin/viber \
        --set FONTCONFIG_FILE ${viber-fontconfig}
      substituteInPlace $out/share/applications/viber.desktop \
        --replace-fail "$out/opt/viber/Viber" "$out/bin/viber"
    '';
  });

  # Kodi hardcodes ~/.kodi unless KODI_DATA is set. It is launched from
  # wofi/sway, which may not carry shell session variables, so bake the
  # default into the binaries. (ADR-0018)
  kodi-xdg = pkgs.symlinkJoin {
    name = "kodi-xdg";
    paths = [ pkgs.kodi ];
    nativeBuildInputs = [ pkgs.makeWrapper ];
    postBuild = ''
      for bin in $out/bin/*; do
        wrapProgram "$bin" --run \
          'export KODI_DATA="''${KODI_DATA:-''${XDG_DATA_HOME:-$HOME/.local/share}/kodi}"'
      done
    '';
  };
in
{
  imports = [
    ./modules/claude-code.nix
  ];

  # Home Manager needs a bit of information about you and the paths it should
  # manage.
  home.username = "pavlos";
  home.homeDirectory = "/home/pavlos";

  # This value determines the Home Manager release that your configuration is
  # compatible with. This helps avoid breakage when a new Home Manager release
  # introduces backwards incompatible changes.
  #
  # You should not change this value, even if you update Home Manager. If you do
  # want to update the value, then make sure to first check the Home Manager
  # release notes.
  home.stateVersion = "23.11"; # Please read the comment before changing.

  # `nixpkgs.config` is owned by the NixOS module
  # (configuration.nix): `home-manager.useGlobalPkgs` makes this profile
  # use the system `pkgs`, and setting nixpkgs options here triggers an
  # evaluation warning.

  # The home.packages option allows you to install Nix packages into your
  # environment.
  home.shellAliases.pip = "noglob pip";
  home.packages = with pkgs; [
    # Wrapper for the sole activation path (ADR-0016). It resolves the
    # dotfiles checkout at runtime (positional arg, current directory,
    # DOTFILES_DIR, or the existing ~/.config/dotfiles pointer), records
    # that location for tools that need the live tree (e.g. Emacs' `init`),
    # then rebuilds from it. Keeps the checkout path out of tracked config.
    #
    # --impure is required: configuration.nix locates the gitignored,
    # machine-specific hardware-configuration.nix via runtime filesystem
    # probing (see .config/nixos/README-HARDWARE-CONFIG.md), which pure
    # flake evaluation can't see.
    (writeShellApplication {
      name = "nixos-switch";
      runtimeInputs = [ git coreutils ];
      text = ''
        set -euo pipefail

        pointer="$HOME/.config/dotfiles"

        repo="''${1:-''${DOTFILES_DIR:-}}"
        if [ -z "$repo" ]; then
          repo="$(git -C "$PWD" rev-parse --show-toplevel 2>/dev/null || true)"
        fi
        if [ -z "$repo" ] && [ -L "$pointer" ]; then
          repo="$(readlink -f "$pointer")"
        fi
        if [ -z "$repo" ] || [ ! -f "$repo/.config/nixos/flake.nix" ]; then
          echo "nixos-switch: cannot find the dotfiles checkout" >&2
          echo "Run from inside it, pass its path, or set DOTFILES_DIR" >&2
          exit 1
        fi

        mkdir -p "$(dirname "$pointer")"
        ln -sfnT "$repo" "$pointer"

        exec sudo nixos-rebuild switch \
          --flake "$repo/.config/nixos#localhost-nixos" --impure
      '';
    })
    # # It is sometimes useful to fine-tune packages, for example, by applying
    # # overrides. You can do that directly here, just don't forget the
    # # parentheses. Maybe you want to install Nerd Fonts with a limited number of
    # # fonts?
    # (pkgs.nerdfonts.override { fonts = [ "FantasqueSansMono" ]; })

    # # You can also create simple shell scripts directly inside your
    # # configuration. For example, this adds a command 'my-hello' to your
    # # environment:
    # (pkgs.writeShellScriptBin "my-hello" ''
    #   echo "Hello, ${config.home.username}!"
    # '')

    # Development tools
    android-tools
    audacity
    awscli2
    azure-cli
    babashka    # Clojure scripting runtime
    caddy
    cargo
    clojure
    cmake
    deskflow
    distrobox
    docker-client
    git-cliff
    gitFull
    glow        # Terminal markdown reader
    gnome-keyring
    gnumake
    go
    gradle
    guile
    gum         # TUI widget toolkit (Gum)
    jdk21
    libsecret
    libvterm
    maven
    meson
    mise
    multimarkdown
    nix
    nodejs_22
    typescript-language-server
    opencode
    opencode-claude-auth
    openssl
    pkg-config  # Build tool for development libraries
    pyright
    (python312.withPackages(ps: with ps; [yapf requests]))
    rclone
    rlwrap
    rustc
    tinymist
    toolbox
    uv
    vscodium
    zsh-completions

    # Wayland/Sway desktop environment components
    brightnessctl
    gammastep
    kanshi
    mako
    playerctl
    polkit_gnome
    # polkit_gnome's agent binary lives under libexec/, which isn't on
    # $PATH, so sway (a plain text file, not Nix-templated) can't exec it
    # by store path directly. Wrap it under a stable name instead.
    (pkgs.writeShellScriptBin "polkit-gnome-agent" ''
      exec ${pkgs.polkit_gnome}/libexec/polkit-gnome-authentication-agent-1
    '')
    satty
    slurp
    swappy
    swayidle
    #swaylock
    #swaylock-effects
    waybar
    wf-recorder
    wl-clipboard  # to be moved to configuration.nix
    wleave
    wlogout
    wob
    wofi

    # Desktop applications
    affine
    # azote  # Not in nixpkgs - could create custom package if needed
    (beeper.overrideAttrs (oldAttrs: {
      buildCommand = builtins.replaceStrings
        ["--set APPIMAGE beeper"]
        ["--set TZ \"Europe/Athens\" --set APPIMAGE beeper"]
        oldAttrs.buildCommand;
    }))
    blueman
    bluetuith
    (pkgs.writeShellScriptBin "bt-backup-keys" ''
      set -euo pipefail
      BACKUP_DIR="''${XDG_CONFIG_HOME:-$HOME}/.config/bluetooth/keys-backup"
      BLUEZ_DIR="/var/lib/bluetooth"

      if [ ! -d "$BLUEZ_DIR" ]; then
          echo "ERROR: $BLUEZ_DIR not found"
          exit 1
      fi

      mkdir -p "$BACKUP_DIR"

      echo "Backing up Bluetooth link keys from $BLUEZ_DIR to $BACKUP_DIR..."
      sudo cp -a "$BLUEZ_DIR"/* "$BACKUP_DIR/"
      sudo chown -R "$(whoami):$(whoami)" "$BACKUP_DIR"

      echo "Done. Backup saved to $BACKUP_DIR"
      echo "NOTE: Contains cryptographic keys. Do not commit to public repos."
    '')
    btop
    darktable
    dbeaver-bin
    discord
    element-desktop
    evince
    font-manager
    foot
    gedit
    gimp
    godot
    handbrake
    imagemagick
    imv
    inkscape
    kodi-xdg
    krita
    libglvnd
    libGL
    libreoffice
    lilypond
    mesa
    microsoft-edge
    mission-center
    mpv
    musescore
    networkmanagerapplet
    nix-software-center.packages.${pkgs.stdenv.hostPlatform.system}.default
    nomacs
    nyxt
    photocraft
    pidgin
    (pkgs.writeShellScriptBin "publii" ''
      export LD_LIBRARY_PATH="${pkgs.libsecret}/lib:$LD_LIBRARY_PATH"
      exec ${pkgs.publii}/bin/Publii \
      --disable-gpu-vsync \
      "$@"
    '')
    qbittorrent
    rhythmbox
    signal-desktop
    # slack
    spotify
    steam
    strawberry
    # stremio
    teams-for-linux
    whatsapp-electron
    thunderbird
    viber
    vlc
    xarchiver  # archive backend for thunar-archive-plugin
    _7zz
    unrar
    ffmpegthumbnailer
    zathura

    # Audio/MIDI support
    alsa-lib
    alsa-plugins
    fluidsynth
    pavucontrol
    qjackctl
    soundfont-fluid

    # Remaining packages
    bsdgames
    curl
    flameshot
    geoclue2
    gnome-control-center
    htop
    iftop
    jq  # For location detection in gammastep service
    logrotate
    mc
    motion
    pv
    qt6.qtbase
    ripgrep
    sqlite  # Database CLI tool and library
    tmux
    unzip
    ventoy
    wdisplays  # Display configuration GUI
    xdg-utils
    xeyes
    yt-dlp
    zsh

    # System libraries and fonts
    cacert  # replaces nss-certs
    dejavu_fonts  # replaces font-dejavu
    font-awesome
    fontconfig
    freefont_ttf  # replaces font-gnu-freefont
    glibcLocales
    liberation_ttf  # replaces font-liberation
    powerline-fonts
  ];

  # Home Manager is pretty good at managing dotfiles. The primary way to manage
  # plain files is through 'home.file'.
  home.file = {
    ".config/docker/cli-plugins/docker-compose".source =
      "${pkgs.docker-compose}/bin/docker-compose";

    # Swaylock config in native format
    # ".config/swaylock/config".source = ./configs/swaylock/config;

    ".local/share/applications/org.qbittorrent.qBittorrent.desktop".text =
      builtins.readFile "${pkgs.qbittorrent}/share/applications/org.qbittorrent.qBittorrent.desktop";

  };

  # Home Manager can also manage your environment variables through
  # 'home.sessionVariables'. These will be explicitly sourced when using a
  # shell provided by Home Manager. If you don't want to manage your shell
  # through Home Manager then you have to manually source 'hm-session-vars.sh'
  # located at either
  #
  #  ~/.nix-profile/etc/profile.d/hm-session-vars.sh
  #
  # or
  #
  #  ~/.local/state/nix/profiles/profile/etc/profile.d/hm-session-vars.sh
  #
  # or
  #
  #  /etc/profiles/per-user/pavlos/etc/profile.d/hm-session-vars.sh
  #
  home.sessionVariables = {
    BROWSER = "firefox";
    EDITOR = "emacs";
    XDG_CONFIG_HOME = "$HOME/.config";
    XDG_CACHE_HOME = "$HOME/.cache";
    XDG_DATA_HOME = "$HOME/.local/share";
    XDG_STATE_HOME = "$HOME/.local/state";
    TMUX_HOME = "$HOME/.config/tmux"; # used by oh-my-tmux
    NIXOS_OZONE_WL = "1";
    DOCKER_CONFIG = "$XDG_CONFIG_HOME/docker";
    NIXPKGS_ALLOW_UNFREE = 1;
    LANG="en_US.UTF-8";
    LC_ALL="en_US.UTF-8";

    # nixpkgs renamed opencode's OPENCODE_CHANNEL from "stable" to
    # "latest"/"prod" (nixpkgs#558549); without this, opencode opens a
    # fresh opencode.db instead of the real session history in
    # opencode-stable.db. Pin it explicitly so it's stable across
    # whichever nixpkgs revision ends up building opencode.
    OPENCODE_DB = "opencode-stable.db";

    # PyEnv configuration
    PYENV_ROOT = "$XDG_DATA_HOME/pyenv";

    # Per-app relocation out of ~ (ADR-0018). Set here, not in .zprofile,
    # so non-login and graphical sessions get them too.
    AWS_CONFIG_FILE = "$XDG_CONFIG_HOME/aws/config";
    AWS_SHARED_CREDENTIALS_FILE = "$XDG_CONFIG_HOME/aws/credentials";
    CARGO_HOME = "$XDG_DATA_HOME/cargo";
    JUPYTER_CONFIG_DIR = "$XDG_CONFIG_HOME/jupyter";
    NPM_CONFIG_USERCONFIG = "$XDG_CONFIG_HOME/npm/npmrc";
    NPM_CONFIG_CACHE = "$XDG_CACHE_HOME/npm";
    PGPASSFILE = "$XDG_CONFIG_HOME/pg/pgpass";
    TMUX_PLUGIN_MANAGER_PATH = "$XDG_DATA_HOME/tmux/plugins";
    _JAVA_OPTIONS = "-Djava.util.prefs.userRoot=$XDG_CONFIG_HOME/java";
    KUBECONFIG = "$XDG_CONFIG_HOME/kube/config";
    KUBECACHEDIR = "$XDG_CACHE_HOME/kube";
    AZURE_CONFIG_DIR = "$XDG_DATA_HOME/azure";
    NUGET_PACKAGES = "$XDG_CACHE_HOME/NuGetPackages";
    DOTNET_CLI_HOME = "$XDG_DATA_HOME/dotnet";
    CHECKPOINT_DISABLE = "1"; # terraform/packer phone-home + ~/.terraform.d
    WGETRC = "$XDG_CONFIG_HOME/wgetrc";
  };

  # Clean PATH management through home-manager
  home.sessionPath = [
    "/etc/profiles/per-user/${config.home.username}/bin" # home-manager packages - HIGHEST PRIORITY
    "$HOME/.local/bin"                 # Local binaries
    "$PYENV_ROOT/bin"                  # PyEnv
  ];

  programs.emacs = {
    enable = true;
    package = pkgs.emacs-pgtk;
    extraPackages = epkgs: [
      epkgs.eat
      epkgs.magit
      epkgs.nix-mode
      epkgs.org-roam
      epkgs.symbol-overlay
      epkgs.vterm
      # Tree-sitter grammars, installed into Emacs' own lib dir (already on
      # treesit-extra-load-path via the emacs wrapper) so they are found no
      # matter how Emacs is launched (sway, terminal, daemon). Previously
      # these were exposed via an EMACS_TREESIT_GRAMMAR_PATH session
      # variable, but sway's `exec emacs` never sourced the shell profile
      # that set it, so the grammars were invisible and typescript/tsx
      # syntax highlighting silently failed to load.
      (epkgs.treesit-grammars.with-grammars (g: with g; [
        tree-sitter-bash
        tree-sitter-cmake
        tree-sitter-cpp
        tree-sitter-css
        tree-sitter-dockerfile
        tree-sitter-go
        tree-sitter-hcl
        tree-sitter-html
        tree-sitter-java
        tree-sitter-javascript
        tree-sitter-json
        tree-sitter-make
        tree-sitter-markdown
        tree-sitter-markdown-inline
        tree-sitter-python
        tree-sitter-rust
        tree-sitter-sql
        tree-sitter-toml
        tree-sitter-tsx
        tree-sitter-typescript
        tree-sitter-xml
        tree-sitter-yaml
      ]))
    ];
  };

  xdg.cacheFile."zsh/zcompcache/.keep".text = "";

  # Complete Emacs configuration management via home-manager
  xdg.configFile."emacs" = {
    source = ./configs/emacs;
    recursive = true;
  };

  # Raw desktop configs deployed verbatim into ~/.config via home-manager.
  # Sources live under ./configs because a flake cannot reference files
  # outside its own root (e.g. ../sway), so they must sit inside the flake.
  xdg.configFile."sway" = {
    source = ./configs/sway;
    recursive = true;
  };

  xdg.configFile."waybar" = {
    source = ./configs/waybar;
    recursive = true;
  };

  xdg.configFile."wofi" = {
    source = ./configs/wofi;
    recursive = true;
  };

  xdg.configFile."tmux" = {
    source = ./configs/tmux;
    recursive = true;
  };

  xdg.configFile."alacritty/alacritty.toml".source =
    ./configs/alacritty/alacritty.toml;

  xdg.configFile."foot/foot.ini".source = ./configs/foot/foot.ini;

  xdg.configFile."Thunar/uca.xml" = {
    source = ./configs/thunar/uca.xml;
    force = true;
  };

  xdg.configFile."mako/config".source = ./configs/mako/config;

  # zsh's dotDir is generated by programs.zsh; deploy only the extras.
  xdg.configFile."zsh/.zprofile".source = ./configs/zsh/.zprofile;
  xdg.configFile."zsh/path-management.zsh".source =
    ./configs/zsh/path-management.zsh;

  # wget hardcodes ~/.wget-hsts; point it at the cache dir via WGETRC.
  xdg.configFile."wgetrc".text = ''
    hsts-file = ${config.xdg.cacheHome}/wget-hsts
  '';

  # TODO(xdg): migrate the remaining raw configs in ../<app> into
  # ./configs/<app> and deploy them via xdg.configFile:
  #   - mpv        -> xdg.configFile."mpv" (mpv.conf, input.conf, scripts/)
  #   - swappy     -> xdg.configFile."swappy/config"
  #   - wlogout    -> xdg.configFile."wlogout" (layout, style.css)
  #   - flashfocus -> xdg.configFile."flashfocus/flashfocus.yml"
  #   - clojure    -> git submodule; decide submodule vs flake input vs nixpkgs
  #   - nix        -> prefer nix.settings over a raw .config/nix/nix.conf
  #   - nixos      -> system-level config, belongs in /etc/nixos (not HM)
  #   - swaylock   -> re-enable programs.swaylock / home.file (config already
  #                   exists at ./configs/swaylock/config)
  # Also flag: sway/config still references ~/.guix-profile (line 58).

  programs.firefox = {
    enable = true;
    configPath = "${config.xdg.configHome}/mozilla/firefox";
    profiles.default = {
      name = "default-release";
      path = "6uzd7b50.default-release-1746201938386";
      isDefault = true;
      settings = {
        "gfx.webrender.software" = true;
        "media.hardware-video-decoding.enabled" = false;
        "webgl.disabled" = true;
      };
    };
  };

  programs.git = {
    enable = true;
    lfs.enable = true;
    package = pkgs.gitFull;
    settings = {
      alias = {
        lg = "log --color --graph --pretty=format:'%Cred%h%Creset -%C(yellow)%d%Creset %s %Cgreen(%cr) %C(bold blue)<%an>%Creset' --abbrev-commit";
        squash-merged = "!f(){ target=\"$\{1:-origin/main}\"; current=$(git branch --show-current); git rev-parse --verify \"$target\" >/dev/null 2>&1 || { echo \"Unknown target branch: $target\" >&2; return 1; }; for b in $(git for-each-ref --format='%(refname:short)' refs/heads/); do case \"$b\" in main|master|develop|\"$current\") continue ;; esac; if [ -z \"$(git cherry \"$target\" \"$b\" | grep '^+')\" ]; then echo \"$b\"; fi; done; }; f";
        prune-squash-merged = "!f(){ target=\"$\{1:-origin/main}\"; git squash-merged \"$target\" | xargs -r git branch -D; }; f";
      };
      core = {
        autocrlf = false;
	      attributesfile = ".gitattributes";
        # sshCommand is now handled by programs.ssh matchBlocks
      };
      diff.clojure.xfuncname = "(^\\(.*|\\s*\\(defn.*)";
      include.path = "git/.config";
      init.defaultBranch = "main";
      merge.conflictStyle = "diff3";
      pull.rebase = false;
      user.email = "pmelissi@gmail.com";
    };
  };

  programs.ssh = {
    enable = true;
    enableDefaultConfig = false;
    settings = lib.mkMerge [
      {
        "gitlab.ithaca.ece.uowm.gr" = {
          IdentityFile = "${config.home.homeDirectory}/.ssh/id_ed25519_metamind";
          PreferredAuthentications = "publickey";
        };
        "91.99.221.110 kraken-1" = {
          HostName = "91.99.221.110";
          IdentityFile = [
            "${config.home.homeDirectory}/.ssh/id_ed25519_hetzner"
            "${config.home.homeDirectory}/.ssh/id_ed25519_deploy"
          ];
          User = "pavlos";
        };
        "testserver" = {
          HostName = "testserver.innovationsprint.eu";
          User = "pmelissinos";
          LocalForward = [
            {bind.port = 8122; host.address = "10.10.10.122"; host.port = 80; }
          ];
        };
        "*" = {
          ForwardAgent = false;
          AddKeysToAgent = "yes";
          Compression = false;
          ServerAliveInterval = 20;
          ServerAliveCountMax = 3;
          HashKnownHosts = false;
          UserKnownHostsFile = "~/.ssh/known_hosts";
          ControlMaster = "no";
          ControlPath = "~/.ssh/master-%r@%n:%p";
          ControlPersist = "no";
          IdentityAgent = "/run/user/1000/ssh-agent.sock";
          TCPKeepAlive = "no";
        };
      }
      (lib.mkIf
        (builtins.pathExists "${config.home.homeDirectory}/.ssh/id_ed25519_github_worklegion")
        {
          "github.com" = {
            HostName = "github.com";
            IdentityFile = "${config.home.homeDirectory}/.ssh/id_ed25519_github_worklegion";
            IdentitiesOnly = true;
          };
        }
      )
    ];
  };

  # Let Home Manager install and manage itself.
  programs.home-manager.enable = true;

  programs.mise = {
    enable = true;
    enableZshIntegration = true;

    globalConfig = {
      settings = {
        idiomatic_version_file_enable_tools = [ "node" "npm" ];
      };
      tools = {
        terraform = "1.15.3";
      };
    };
  };

  # Enable swaylock but manage config file manually via home.file
  # programs.swaylock.enable = true;

  programs.zsh = {
    enable = true;
    enableCompletion = true;
    autosuggestion.enable = true;
    syntaxHighlighting.enable = true;
    history.path = "${config.xdg.stateHome}/zsh/history";
    dotDir = "${config.xdg.configHome}/zsh";
    plugins = [
      {
        name = "theme-and-appearance";
        file = "scripts/theme-and-appearance.zsh";
        src = ./configs/zsh;
      }
      {
        name = "theme-agnosterp";
        file = "theme-agnosterp.zsh";
        src = ./configs/zsh;
      }
    ];
    initContent = (builtins.readFile ./.zshrc);
  };
  #users.users.pavlos.shell = pkgs.zsh;

  # services.gpg-agent = {
  #   enable = true;
  #   defaultCacheTtl = 1800;
  #   enableSshSupport = true;
  #   # pinentryPackage = pkgs.pinentry-qt;
  #   # pinentryPackage = pkgs.pinentry-gnome3;
  #   # pinentryPackage = pkgs.pinentry-curses;
  #   pinentryPackage = pkgs.pinentry;
  #   # pinentryFlavor = "curses";
  # };

  services.gnome-keyring = {
    enable = true;
    components = [ "pkcs11" "secrets" ];
  };

  services.udiskie = {
    enable = true;
    automount = true;
    notify = true;
    tray = "auto";
  };

  services.swayosd.enable = true;

  xdg.configFile."systemd/user/graphical-session.target.d/override.conf".text = ''
    [Unit]
    RefuseManualStart=no
    RefuseManualStop=no
    StopWhenUnneeded=no
  '';

  # Declarative logrotate configuration managed as home files
  home.file.".config/logrotate/logrotate.conf" = {
    text = ''
      # Personal logrotate configuration

      # Slack logs
      ${config.home.homeDirectory}/.config/Slack/logs/*.log {
          size 5M
          rotate 3
          compress
          delaycompress
          missingok
          notifempty
          create 644 ${config.home.username} ${config.home.username}
      }

      # Antigen debug log
      ${config.home.homeDirectory}/.cache/antigen/debug.log {
          size 1M
          rotate 3
          compress
          delaycompress
          missingok
          notifempty
          create 644 ${config.home.username} ${config.home.username}
          postrotate
              # Truncate to prevent excessive growth
              if [ -f ${config.home.homeDirectory}/.cache/antigen/debug.log ]; then
                  tail -n 5000 ${config.home.homeDirectory}/.cache/antigen/debug.log > ${config.home.homeDirectory}/.cache/antigen/debug.log.tmp
                  mv ${config.home.homeDirectory}/.cache/antigen/debug.log.tmp ${config.home.homeDirectory}/.cache/antigen/debug.log
              fi
          endscript
      }

      # Emacs logs (if they exist, they should be in .cache according to XDG)
      ${config.home.homeDirectory}/.cache/emacs/*.log {
          size 2M
          rotate 2
          compress
          delaycompress
          missingok
          notifempty
          create 644 ${config.home.username} ${config.home.username}
      }
    '';
  };

  # Systemd user services for automated maintenance
  systemd.user.services.log-cleanup = {
    Unit = {
      Description = "Daily log rotation and system cleanup";
      After = [ "graphical-session.target" ];
    };
    Service = {
      Type = "oneshot";
      ExecStart = "${pkgs.writeShellScript "log-cleanup" ''
        set -euo pipefail

        # Cache size limits (in MB)
        CACHE_LIMIT_TOTAL=2048      # 2GB total cache size limit
        CACHE_LIMIT_DIR=512         # 512MB per directory limit
        CACHE_WARNING_THRESHOLD=1536 # Warn at 1.5GB usage

        echo "[$(date)] Starting automated log cleanup with cache monitoring"

        # Monitor cache size before cleanup
        cache_size_mb=$(du -sm ${config.home.homeDirectory}/.cache 2>/dev/null | cut -f1 || echo "0")
        echo "Cache directory size: ''${cache_size_mb}MB"

        if [ "$cache_size_mb" -gt "$CACHE_WARNING_THRESHOLD" ]; then
          echo "WARNING: Cache size ($cache_size_mb MB) exceeds warning threshold ($CACHE_WARNING_THRESHOLD MB)"
        fi

        # Run logrotate first
        ${pkgs.logrotate}/bin/logrotate -s ${config.home.homeDirectory}/.local/state/logrotate.state ${config.home.homeDirectory}/.config/logrotate/logrotate.conf 2>/dev/null || true

        # Slack log management - truncate files that are still too large
        find ${config.home.homeDirectory}/.config/Slack/logs -name "*.log" -size +5M -exec sh -c 'tail -c 1048576 "$1" > "$1.tmp" && mv "$1.tmp" "$1"' _ {} \; 2>/dev/null || true

        # Enhanced cache cleanup with size monitoring
        echo "Starting cache cleanup phase..."

        # Clean temporary files first
        find ${config.home.homeDirectory}/.cache -name "*.tmp" -mtime +7 -delete 2>/dev/null || true
        find ${config.home.homeDirectory}/.cache -name "*.log" -size +10M -mtime +30 -delete 2>/dev/null || true

        # Monitor individual cache directories that exceed size limits
        for cache_dir in ${config.home.homeDirectory}/.cache/*/; do
          if [ -d "$cache_dir" ]; then
            dir_size_mb=$(du -sm "$cache_dir" 2>/dev/null | cut -f1 || echo "0")
            dir_name=$(basename "$cache_dir")

            if [ "$dir_size_mb" -gt "$CACHE_LIMIT_DIR" ]; then
              echo "Directory $dir_name exceeds limit: ''${dir_size_mb}MB > ''${CACHE_LIMIT_DIR}MB"

              # Clean old files more aggressively for oversized directories
              find "$cache_dir" -type f -mtime +14 -delete 2>/dev/null || true
              find "$cache_dir" -type f -size +50M -mtime +7 -delete 2>/dev/null || true

              # Re-check size after cleanup
              new_size_mb=$(du -sm "$cache_dir" 2>/dev/null | cut -f1 || echo "0")
              echo "Directory $dir_name after cleanup: ''${new_size_mb}MB"
            fi
          fi
        done

        # If total cache still exceeds limit, perform aggressive cleanup
        cache_size_after_mb=$(du -sm ${config.home.homeDirectory}/.cache 2>/dev/null | cut -f1 || echo "0")
        if [ "$cache_size_after_mb" -gt "$CACHE_LIMIT_TOTAL" ]; then
          echo "Cache still exceeds total limit ($cache_size_after_mb MB > $CACHE_LIMIT_TOTAL MB), performing aggressive cleanup"

          # Remove files older than 3 days from oversized cache
          find ${config.home.homeDirectory}/.cache -type f -mtime +3 -delete 2>/dev/null || true
          # Remove large files older than 1 day
          find ${config.home.homeDirectory}/.cache -type f -size +20M -mtime +1 -delete 2>/dev/null || true

          final_cache_size_mb=$(du -sm ${config.home.homeDirectory}/.cache 2>/dev/null | cut -f1 || echo "0")
          echo "Final cache size after aggressive cleanup: ''${final_cache_size_mb}MB"
        fi

        # Clean trash (keep files less than 30 days old)
        find ${config.home.homeDirectory}/.local/share/Trash/files -mtime +30 -delete 2>/dev/null || true
        find ${config.home.homeDirectory}/.local/share/Trash/info -mtime +30 -delete 2>/dev/null || true

        # Vacuum SQLite databases to reclaim space
        for db in $(find ${config.home.homeDirectory}/.config -name "*.db" -o -name "*.sqlite" 2>/dev/null); do
          ${pkgs.sqlite}/bin/sqlite3 "$db" "VACUUM;" 2>/dev/null || true
        done

        # Final cache size report
        final_total_mb=$(du -sm ${config.home.homeDirectory}/.cache 2>/dev/null | cut -f1 || echo "0")
        space_freed=$((cache_size_mb - final_total_mb))
        echo "Cache cleanup summary: freed ''${space_freed}MB (''${cache_size_mb}MB -> ''${final_total_mb}MB)"

        echo "[$(date)] Automated log cleanup completed with cache monitoring"
      ''}";
      StandardOutput = "journal";
      StandardError = "journal";
    };
  };

  systemd.user.timers.log-cleanup = {
    Unit = {
      Description = "Run log cleanup daily at random time";
      Requires = [ "log-cleanup.service" ];
    };
    Timer = {
      OnCalendar = "daily";
      RandomizedDelaySec = "30m";
      Persistent = true;
    };
    Install = {
      WantedBy = [ "timers.target" ];
    };
  };

  # Mako notification daemon service
  systemd.user.services.mako = {
    Unit = {
      Description = "Mako notification daemon";
      Documentation = "man:mako(1)";
      PartOf = [ "graphical-session.target" ];
      After = [ "graphical-session.target" ];
    };
    Service = {
      Type = "dbus";
      BusName = "org.freedesktop.Notifications";
      ExecStart = "${pkgs.mako}/bin/mako";
      ExecReload = "${pkgs.mako}/bin/makoctl reload";
      Restart = "on-failure";
      RestartSec = "5s";
    };
    Install = {
      WantedBy = [ "graphical-session.target" ];
    };
  };

  # Health monitoring service for critical user services
  systemd.user.services.service-health-check = {
    Unit = {
      Description = "Monitor health of critical user services";
      After = [ "graphical-session.target" ];
    };
    Service = {
      Type = "oneshot";
      ExecStart = "${pkgs.writeShellScript "service-health-check" ''
        set -eo pipefail

        echo "[$(date)] Starting service health check"

        # List of critical services to monitor
        services="mako.service log-cleanup.timer"

        # Health check results
        healthy=0
        unhealthy=0
        total=0

        for service in $services; do
          echo "Checking service: $service"
          total=$((total + 1))

          # Get service status
          if status=$(systemctl --user is-active "$service" 2>/dev/null); then
            case "$status" in
              "active")
                echo "✓ $service is active"
                healthy=$((healthy + 1))
                ;;
              "inactive")
                echo "- $service is inactive (normal for timers)"
                healthy=$((healthy + 1))
                ;;
              "failed")
                echo "✗ $service has failed"
                unhealthy=$((unhealthy + 1))

                # Try to restart failed services (not timers)
                if echo "$service" | grep -q "\.service$"; then
                  echo "Attempting to restart $service"
                  if systemctl --user restart "$service" 2>/dev/null; then
                    if new_status=$(systemctl --user is-active "$service" 2>/dev/null); then
                      echo "Restart succeeded: $service is now $new_status"
                      if [ "$new_status" = "active" ]; then
                        healthy=$((healthy + 1))
                        unhealthy=$((unhealthy - 1))
                      fi
                    fi
                  else
                    echo "Restart failed for $service"
                  fi
                fi
                ;;
              *)
                echo "? $service status: $status"
                unhealthy=$((unhealthy + 1))
                ;;
            esac
          else
            echo "! $service: not found or inaccessible"
            unhealthy=$((unhealthy + 1))
          fi

          echo ""
        done

        # Summary report
        echo "=== Health Check Summary ==="
        echo "Total services: $total"
        echo "Healthy: $healthy"
        echo "Unhealthy: $unhealthy"

        if [ "$unhealthy" -eq 0 ]; then
          echo "✓ All services are healthy"
        else
          echo "⚠ $unhealthy service(s) need attention"
        fi

        echo "[$(date)] Service health check completed"
      ''}";
      StandardOutput = "journal";
      StandardError = "journal";
    };
  };

  # Timer for regular health checks
  systemd.user.timers.service-health-check = {
    Unit = {
      Description = "Run service health check every 30 minutes";
      Requires = [ "service-health-check.service" ];
    };
    Timer = {
      OnCalendar = "*:0/30";  # Every 30 minutes
      Persistent = true;
    };
    Install = {
      WantedBy = [ "timers.target" ];
    };
  };

  # Gammastep service with automatic location detection
  systemd.user.services.gammastep = {
    Unit = {
      Description = "Blue light filter";
      After = [ "graphical-session.target" ];
      PartOf = [ "graphical-session.target" ];
    };
    Service = {
      ExecStart = "${pkgs.writeShellScript "gammastep-with-location" ''
        set -euo pipefail

        # Default coordinates (fallback)
        THESS_LAT="40.6"
        THESS_LON="22.9"

        # Try to get current location
        if GEOINFO=$(${pkgs.curl}/bin/curl -s --connect-timeout 5 "https://ipapi.co/json/" 2>/dev/null); then
          LAT=$(printf '%s\n' "$GEOINFO" | ${pkgs.jq}/bin/jq -r '.latitude // empty' 2>/dev/null)
          LON=$(printf '%s\n' "$GEOINFO" | ${pkgs.jq}/bin/jq -r '.longitude // empty' 2>/dev/null)

          if [ -n "$LAT" ] && [ -n "$LON" ] && [ "$LAT" != "null" ] && [ "$LON" != "null" ]; then
            CITY=$(printf '%s\n' "$GEOINFO" | ${pkgs.jq}/bin/jq -r '.city // "Unknown"' 2>/dev/null)
            echo "Using detected location: $CITY ($LAT, $LON)"
          else
            echo "Using fallback location: Thessaloniki ($THESS_LAT, $THESS_LON)"
          fi
        else
          echo "Location detection failed, using fallback: Thessaloniki ($THESS_LAT, $THESS_LON)"
        fi

        exec ${pkgs.gammastep}/bin/gammastep -l "$LAT:$LON" -t 5500:3700 -m wayland
      ''}";
      Restart = "on-failure";
      RestartSec = 3;
    };
    Install.WantedBy = [ "graphical-session.target" ];
  };


  xdg.mimeApps = {
    enable = true;
    defaultApplications = {
      # Web browsing - using Firefox Nightly as your default
      "x-scheme-handler/http" = "firefox.desktop";
      "x-scheme-handler/https" = "firefox.desktop";
      "x-scheme-handler/ftp" = "firefox.desktop";
      "x-scheme-handler/chrome" = "firefox.desktop";
      "text/html" = "firefox.desktop";
      "application/x-extension-htm" = "firefox.desktop";
      "application/x-extension-html" = "firefox.desktop";
      "application/x-extension-shtml" = "firefox.desktop";
      "application/xhtml+xml" = "firefox.desktop";
      "application/x-extension-xhtml" = "firefox.desktop";
      "application/x-extension-xht" = "firefox.desktop";

      # Video files - using Celluloid as default
      "video/mp4" = "io.github.celluloid_player.Celluloid.desktop";
      "video/mpeg" = "io.github.celluloid_player.Celluloid.desktop";

      # Email
      "x-scheme-handler/mailto" = "userapp-Daily-HMC2R1.desktop";
      "message/rfc822" = "userapp-Daily-HMC2R1.desktop";
      "x-scheme-handler/mid" = "userapp-Daily-HMC2R1.desktop";

      # News/RSS
      "x-scheme-handler/news" = "userapp-Daily-SYH9Q1.desktop";
      "x-scheme-handler/snews" = "userapp-Daily-SYH9Q1.desktop";
      "x-scheme-handler/nntp" = "userapp-Daily-SYH9Q1.desktop";
      "x-scheme-handler/feed" = "userapp-Daily-GT38Q1.desktop";
      "application/rss+xml" = "userapp-Daily-GT38Q1.desktop";
      "application/x-extension-rss" = "userapp-Daily-GT38Q1.desktop";

      # Calendar
      "x-scheme-handler/webcal" = "userapp-Daily-8YM9Q1.desktop";
      "text/calendar" = "userapp-Daily-8YM9Q1.desktop";
      "application/x-extension-ics" = "userapp-Daily-8YM9Q1.desktop";
      "x-scheme-handler/webcals" = "userapp-Daily-8YM9Q1.desktop";

      # Social/Communication
      "x-scheme-handler/tootle" = "com.github.bleakgrey.tootle.desktop";
      "x-scheme-handler/viber" = "viber.desktop";

      # Archives
      "application/zip" = "xarchiver.desktop";
      "application/x-7z-compressed" = "xarchiver.desktop";
      "application/x-rar" = "xarchiver.desktop";
      "application/vnd.rar" = "xarchiver.desktop";
      "application/x-tar" = "xarchiver.desktop";
      "application/gzip" = "xarchiver.desktop";
      "application/x-compressed-tar" = "xarchiver.desktop";
      "application/x-xz-compressed-tar" = "xarchiver.desktop";

      # Other
      "inode/directory" = "thunar.desktop";
    };

    associations.added = {
      # Web browsers alternatives
      "x-scheme-handler/http" = [
        "firefox.desktop"
        "firefox-wayland.desktop"
      ];
      "x-scheme-handler/https" = [
        "firefox.desktop"
        "firefox-wayland.desktop"
      ];
      "text/html" = [
        "firefox.desktop"
        "firefox-wayland.desktop"
      ];

      # Video players alternatives
      "video/mp4" = [
        "io.github.celluloid_player.Celluloid.desktop"
        "mpv.desktop"
        "vlc.desktop"
      ];
      "video/x-matroska" = [
        "mpv.desktop"
        "io.github.celluloid_player.Celluloid.desktop"
      ];

      # Image viewers
      "image/jpeg" = [
        "imv-dir.desktop"
        "swappy.desktop"
        "imv.desktop"
      ];
    };
  };
}
