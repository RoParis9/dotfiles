#!/usr/bin/env bash
# Applies wallust-generated colors to the live session without a full
# hyprland config reload (avoids a visible flash/blink on the borders).

source "$HOME/.cache/wallust/hyprland-colors.sh"

hyprctl eval "hl.config({ general = { col = {
  active_border   = { colors = {\"rgba(${color4}ee)\", \"rgba(${color2}ee)\"}, angle = 45 },
  inactive_border = \"rgba(${color0}aa)\",
} } })"

pkill -SIGUSR2 waybar
