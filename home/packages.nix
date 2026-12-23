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
  # The home.packages option allows you to install Nix packages into your
  # environment.
  home.packages = with pkgs; [
    # Wrapper for the sole activation path (ADR-0016). It resolves the
    # dotfiles checkout at runtime (positional arg, current directory,
    # DOTFILES_DIR, or the existing ~/.config/dotfiles pointer), records
    # that location for tools that need the live tree (e.g. Emacs' `init`),
    # then rebuilds from it. Keeps the checkout path out of tracked config.
    #
    # --impure is required: configuration.nix locates the gitignored,
    # machine-specific hardware-configuration.nix via runtime filesystem
    # probing (see nixos/README-HARDWARE-CONFIG.md), which pure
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
        if [ -z "$repo" ] || [ ! -f "$repo/flake.nix" ]; then
          echo "nixos-switch: cannot find the dotfiles checkout" >&2
          echo "Run from inside it, pass its path, or set DOTFILES_DIR" >&2
          exit 1
        fi

        mkdir -p "$(dirname "$pointer")"
        ln -sfnT "$repo" "$pointer"

        exec sudo nixos-rebuild switch \
          --flake "$repo#legion" --impure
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
    # Only for its python3.14 binary: `uv run --python 3.14` (Claude Code's
    # Langfuse hook) needs one, and uv's downloaded builds can't run on
    # NixOS. lowPrio keeps python3 at 3.12.
    (lib.lowPrio python314)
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
    nix-software-center.packages.${pkgs.stdenv.hostPlatform.system}.default
    nomacs
    nyxt
    photocraft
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

    ".local/share/applications/org.qbittorrent.qBittorrent.desktop".text =
      builtins.readFile "${pkgs.qbittorrent}/share/applications/org.qbittorrent.qBittorrent.desktop";

  };
}
