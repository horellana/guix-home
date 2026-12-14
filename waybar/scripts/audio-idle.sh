#!/bin/sh
# sway-audio-idle-inhibit emits {"text": "", "alt": ...} on every change.
# Waybar hides a custom module whose text is empty, so give text a value
# while there is audio; with "none" it stays empty and the module hides.
stdbuf -oL sway-audio-idle-inhibit --dry-print-both-waybar |
    sed -u '/"alt": "none"/!s/"text": ""/"text": "on"/'
