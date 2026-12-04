# Runbook: Black screen after resuming from sleep

## Symptom

After suspend (lid close or idle), the display stays dark on resume and
you end up long-pressing the power button.

## First: is the system really hung?

Boot again, then look at the previous boot:

```bash
journalctl -b -1 -k --no-pager | grep -Ei 'nvidia|nouveau|Xid|PM: suspend'
journalctl -b -1 -t systemd-logind --no-pager | grep -Ei 'power key|lid'
```

A logged `Power key pressed short` after the resume means the system was
alive and only the display was dead. `Operation 'suspend' finished` with
nothing after it points to a real hang instead.

## Known cause (ADR-0019)

Under nouveau the NVIDIA GPU faulted on resume:

```
nouveau 0000:01:00.0: gsp: mmu fault queued
nouveau ... errored - disabling channel
```

Fixed by the NVIDIA open modules (`.config/nixos/legion-nvidia.nix`). If
you still see `NVRM: Xid` lines, the fix did not hold; note the Xid
number and the kernel and driver versions.

## Recovery without a hard power-off

1. Try a VT: `Ctrl+Alt+F2`, log in, then `swaymsg -s $(ls /run/user/$UID/sway-ipc.*.sock | head -1) 'output * enable'`
   or restart the session with `systemctl restart greetd` (this ends
   your session).
2. If the VT is dead too, a **short** power-key press asks logind for a
   clean shutdown. The long press is only needed if that does nothing.

## Checks after the fix

```bash
lsmod | grep -E '^nvidia|nouveau'        # nvidia only
systemctl status nvidia-suspend nvidia-resume
grep PreserveVideoMemory /proc/driver/nvidia/params   # 1
cat /sys/bus/pci/devices/0000:01:00.0/power/runtime_status
```
