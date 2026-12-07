# Runbook: Wi-Fi keeps disconnecting (missed beacons)

## Symptom

Wi-Fi drops and reconnects every few seconds to minutes. Apps stall
briefly. `nmcli` shows the connection as up again 1-2 s later.

## Confirm it's this

```bash
journalctl -b --no-pager | grep -c CTRL-EVENT-DISCONNECTED
journalctl -b -k --no-pager | grep -i 'missed beacons' | tail
journalctl -b --no-pager -t wpa_supplicant | grep DISCONNECTED | tail -3
```

Matching signature: `reason=4 locally_generated=1` (we gave up after
inactivity) preceded by `iwlwifi: missed beacons exceeds threshold`. The
card stopped hearing the AP's beacons.

Also check which AP and signal you have:

```bash
nmcli -f IN-USE,BSSID,CHAN,SIGNAL dev wifi list
```

## Observed (2026-12-07, Legion, AX211, iwlwifi)

485 drops in one day, all against one AP (5 GHz ch 48, signal ~49%).
Earlier days on other APs had 1-12. So the AP/location is the main
suspect; config can only make the card more tolerant.

## Fixes, in order

1. Firmware power management off: `options iwlmvm power_scheme=1`
   (in `boot.extraModprobeConfig`, `nixos/configuration.nix`). Needs
   `nixos-switch` and a reboot. Verify:
   `cat /sys/module/iwlmvm/parameters/power_scheme` prints `1`.
2. Test only if drops continue: add `options iwlwifi disable_11ax=1`
   (some APs mishandle the AX211's 802.11ax mode). Keep it only if it
   measurably helps.
3. Physical: move closer, prefer 2.4 GHz if the AP offers it, and check
   whether other devices drop on the same AP.

NetworkManager's `wifi.powersave = false` is already set and does not
cover the firmware setting in step 1.
