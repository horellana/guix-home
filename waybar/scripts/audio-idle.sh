#!/bin/sh
# Waybar indicator that combines the two ways of keeping the laptop awake:
#   - automatic: sway-audio-idle-inhibit sees audio playing (blue eye)
#   - manual: the flag file exists, so the swayidle service starts without
#     its timeouts (white eye); clicking toggles it.
# `audio-idle.sh toggle` flips the flag, restarts swayidle and kills the
# monitor so the loop below re-emits the state at once.
FLAG="/run/user/$(id -u)/idle-manual"

if [ "$1" = toggle ]; then
    if [ -e "$FLAG" ]; then rm -f "$FLAG"; else : > "$FLAG"; fi
    herd restart swayidle >/dev/null 2>&1
    pkill -f -- '--dry-print-both-waybar'
    exit 0
fi

emit() { # $1 = alt, $2 = tooltip
    printf '{"text": "on", "alt": "%s", "class": "%s", "tooltip": "%s"}\n' "$1" "$1" "$2"
}

while :; do
    stdbuf -oL sway-audio-idle-inhibit --dry-print-both-waybar |
    while read -r line; do
        if [ -e "$FLAG" ]; then
            emit manual "Bloqueo y suspensión desactivados a mano (clic para reactivar)"
        else
            case "$line" in
                *'"alt": "none"'*) emit off "Clic para no bloquear ni suspender" ;;
                *) emit audio "Hay audio: no se bloquea ni suspende" ;;
            esac
        fi
    done
    sleep 0.3
done
