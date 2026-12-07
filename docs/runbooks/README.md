# Runbooks

Task-oriented, step-by-step procedures for recognizing and recovering from
specific operational failures in this environment — the "how-to" quadrant
of this repo's documentation (see [Diataxis](https://diataxis.fr) and
`CLAUDE.md`'s Documentation Structure section). Each runbook assumes you've
already hit the symptom and want the fix, not the reasoning behind it.

For *why* a system is built the way it is, see
[`docs/architecture/adr/`](../architecture/adr/) instead.

| Runbook | Symptom |
|---|---|
| [Beeper won't launch](beeper-wont-launch.md) | No window, no error, exit code 0 |
| [Beeper can't send images on Signal](beeper-signal-image-upload-fails.md) | Signal attachments fail; log shows "upload attributes ... 400" |
| [opencode sessions missing](opencode-sessions-missing.md) | Old sessions gone after a package update |
| [Screen share fails](screen-share-no-output.md) | Teams share aborts; portal logs "no output found" |
| [Black screen after resume](black-screen-after-resume.md) | Display stays dark after suspend; forced power-off |
| [Wi-Fi drops (missed beacons)](wifi-drops-missed-beacons.md) | Reconnects every few seconds; iwlwifi logs "missed beacons" |
