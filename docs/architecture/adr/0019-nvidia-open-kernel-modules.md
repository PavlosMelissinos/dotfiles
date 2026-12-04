# ADR-0019: NVIDIA Open Kernel Modules with PRIME Offload

**Date**: 2026-12-04
**Status**: Accepted

## Context

The work laptop (Lenovo Legion Slim 7 16IRH8) has an Intel Iris Xe iGPU
and an NVIDIA RTX 4070 Max-Q (AD106M). The eDP panel and the USB-C/DP
ports are wired to the Intel GPU; the **HDMI port is wired to the NVIDIA
GPU**, so sway has to drive that GPU to use the HDMI monitor.

The NVIDIA GPU ran on nouveau, and on some resumes from suspend the
display never came back (Nov 10, Nov 18 and Dec 4, boots -4, -3 and -1 in
the journal). Every time the kernel log showed:

```
nouveau 0000:01:00.0: gsp: mmu fault queued
nouveau ... fifo:...:[sway[PID]] errored - disabling channel
```

The system stayed alive (logind logged the short power-key press and
shutdown was clean); only the display was dead. Forcing a power-off was
the only recovery the user knew.

## Decision

Use NVIDIA's **open kernel modules** (`hardware.nvidia.open = true`) with
PRIME offload, in `.config/nixos/legion-nvidia.nix`:

- Intel renders the desktop; the NVIDIA GPU renders on demand
  (`nvidia-offload <cmd>`) and drives HDMI.
- `modesetting` and `powerManagement` (nvidia-suspend/resume services,
  preserved video memory) are on. These are what nouveau lacked on resume.
- `finegrained` power management lets the dGPU power off when idle.
- Sway needs `--unsupported-gpu`, set through `programs.sway.extraOptions`
  and on the greetd greeter's sway command, otherwise login breaks.
- The module is gated on `networking.hostName == "legion"` because
  `configuration.nix` is shared with the home machine.

## Alternatives Considered

- **Disable the NVIDIA GPU (blacklist nouveau)**: fully open and the
  most reliable, but the HDMI port stops working and there is no dGPU
  performance.
- **Stay on nouveau**: keeps the fully open stack, but the resume fault is
  in nouveau's GSP path and has no known mitigation here.

## Consequences

- The kernel side is open source; the userspace libraries (OpenGL,
  Vulkan, CUDA) and firmware remain proprietary.
- Needs a reboot to switch drivers; the previous GRUB generation is the
  rollback.
- The NVIDIA package follows the pinned nixpkgs. A kernel bump can break
  the module until nixpkgs catches up.
- If sway ever renders on the NVIDIA GPU instead of Intel, set
  `WLR_DRM_DEVICES` with udev-created symlinks (the by-path names contain
  colons, which wlroots can't parse).
- Related runbook: `docs/runbooks/black-screen-after-resume.md`.
