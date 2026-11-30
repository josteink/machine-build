#!/bin/bash

# Waybar lives next to this script in the dotfiles tree. HYPR_THEME=indigo
# selects the legacy SGI Indigo Magic panel; everything else, including an
# unset variable, uses the Dracula-SGI panel.

DOTFILES="$(cd "$(dirname "$(readlink -f "$0")")/.." && pwd)"

case "${HYPR_THEME:-dracula-sgi}" in
    indigo)
        CONFIG="$DOTFILES/waybar/config.indigo"
        STYLE="$DOTFILES/waybar/style.indigo.css"
        ;;
    *)
        CONFIG="$DOTFILES/waybar/config.dracula-sgi"
        STYLE="$DOTFILES/waybar/style.dracula-sgi.css"
        ;;
esac

export HYPR_DOTFILES="$DOTFILES"
export HYPR_THEME="${HYPR_THEME:-dracula-sgi}"

CONFIG_FILES="$CONFIG $STYLE"

trap "killall waybar" EXIT

while true; do
    waybar -c "$CONFIG" -s "$STYLE" &
    inotifywait -e create,modify $CONFIG_FILES
    killall waybar
done
