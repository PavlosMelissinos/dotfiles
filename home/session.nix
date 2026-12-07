{ config, lib, pkgs, ... }:

{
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

  # wget hardcodes ~/.wget-hsts; point it at the cache dir via WGETRC.
  xdg.configFile."wgetrc".text = ''
    hsts-file = ${config.xdg.cacheHome}/wget-hsts
  '';
}
