# NVIDIA RTX 4070 Max-Q (AD106M) on the Legion Slim 7 16IRH8.
#
# Replaces nouveau, whose GSP path faults on resume from suspend and
# leaves sway with no working display. Uses NVIDIA's open kernel
# modules with PRIME offload: Intel draws the desktop, the NVIDIA GPU
# renders on demand (`nvidia-offload <cmd>`) and drives the HDMI port.
# See docs/architecture/adr/0019-nvidia-open-kernel-modules.md.
#
# configuration.nix is shared with the home machine, so everything
# here is gated on the work machine's hostname.
{ config, lib, ... }:
lib.mkIf (config.networking.hostName == "legion") {
  # Loads the driver; this also applies on Wayland.
  services.xserver.videoDrivers = [ "nvidia" ];

  hardware.nvidia = {
    open = true; # open kernel modules (recommended for Turing and newer)
    modesetting.enable = true;
    # nvidia-suspend/resume services + PreserveVideoMemoryAllocations
    powerManagement.enable = true;
    # RTD3: power the dGPU off when idle
    powerManagement.finegrained = true;
    nvidiaSettings = false;
    package = config.boot.kernelPackages.nvidiaPackages.stable;

    prime = {
      offload.enable = true;
      offload.enableOffloadCmd = true; # provides `nvidia-offload`
      intelBusId = "PCI:0:2:0";
      nvidiaBusId = "PCI:1:0:0";
    };
  };

  # sway refuses to start with the proprietary module loaded without
  # this flag. The greetd session in configuration.nix needs it too.
  programs.sway.extraOptions = [ "--unsupported-gpu" ];
}
