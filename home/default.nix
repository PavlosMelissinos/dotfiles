{ ... }:

{
  imports = [
    ./claude-code.nix
    ./desktop.nix
    ./editor.nix
    ./maintenance.nix
    ./packages.nix
    ./programs.nix
    ./session.nix
    ./shell.nix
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

  # Let Home Manager install and manage itself.
  programs.home-manager.enable = true;

  # Tracked but not deployed yet (mpv, flashfocus, swaylock, u2f scripts,
  # pavolume): see "Not-yet-deployed configs" in docs/REMAINING_TASKS.md.
}
