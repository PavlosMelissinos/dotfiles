{ config, lib, pkgs, ... }:

{
  # Raw desktop configs deployed verbatim into ~/.config via home-manager:
  # ../config/<app> lands at ~/.config/<app> (ADR-0020).
  xdg.configFile."sway" = {
    source = ../config/sway;
    recursive = true;
  };

  xdg.configFile."waybar" = {
    source = ../config/waybar;
    recursive = true;
  };

  xdg.configFile."wofi" = {
    source = ../config/wofi;
    recursive = true;
  };

  xdg.configFile."Thunar/uca.xml" = {
    source = ../config/thunar/uca.xml;
    force = true;
  };

  # Teams: Greek accents detach from letters without a complete Greek
  # font (its Segoe UI webfont has none). config.json is deliberately
  # not deployed: Teams rewrites it from its Settings menu, so it must
  # stay writable. It needs appearance.cssLocation pointing at this file.
  xdg.configFile."teams-for-linux/greek-fonts.css".source =
    ../config/teams-for-linux/greek-fonts.css;

  xdg.configFile."mako/config".source = ../config/mako/config;


  xdg.configFile."swappy/config".source = ../config/swappy/config;

  # wlogout: the icon paths in style.css are a placeholder, because the
  # icons only exist inside the package's store path.
  xdg.configFile."wlogout/layout".source = ../config/wlogout/layout;
  xdg.configFile."wlogout/style.css".text =
    builtins.replaceStrings [ "@wlogout@" ] [ "${pkgs.wlogout}" ]
      (builtins.readFile ../config/wlogout/style.css);

  # Enable swaylock but manage config file manually via home.file
  # programs.swaylock.enable = true;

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
