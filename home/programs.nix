{ config, lib, pkgs, ... }:

{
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
}
