#!/usr/bin/env bash
# Shows Caps/Num/Scroll Lock in the bar, aggregated across every keyboard.
#
# Sway's default `keyboard_grouping smart` only syncs the active layout
# across grouped keyboards, not lock-key LED state: each physical keyboard
# lights its own Caps/Num/Scroll Lock independently (see PROP-0019). A
# single-device watcher (waybar's built-in keyboard-state module, or a
# hardcoded /sys/class/leds/inputN path) misses every press made on a
# different keyboard. Glob across all keyboards instead and treat a lock
# as "on" if ANY of them reports it on, so this stays correct regardless
# of which keyboard was used and survives /sys/class/leds renumbering
# across boots.
set -euo pipefail

is_locked() {
    local suffix="$1"
    for f in /sys/class/leds/input*::"${suffix}"/brightness; do
        [[ -e "$f" ]] || continue
        [[ "$(cat "$f" 2>/dev/null)" != "0" ]] && { echo 1; return; }
    done
    echo 0
}

locked_icon=$''
unlocked_icon=$''

caps="$(is_locked capslock)"
num="$(is_locked numlock)"
scroll="$(is_locked scrolllock)"

segment() {
    local on="$1" label="$2"
    local icon=$unlocked_icon alpha="40%"
    if [[ "$on" == "1" ]]; then
        icon=$locked_icon
        alpha="100%"
    fi
    printf "<span alpha='%s'>%s %s</span>" "$alpha" "$label" "$icon"
}

text="$(segment "$caps" '⇪')  $(segment "$num" 'NUM')  $(segment "$scroll" 'SCR')"

class="unlocked"
[[ "$caps$num$scroll" == *1* ]] && class="locked"

printf '{"text": "%s", "tooltip": "Caps/Num/Scroll Lock (any keyboard)", "class": "%s"}\n' "$text" "$class"
