#!/usr/bin/env bash

# Start awww-daemon if not already running
pgrep -x awww-daemon > /dev/null || awww-daemon &

# Wait a bit longer for Wayland to initialize
sleep 1

# Pick a random wallpaper
WALLPAPER=$(find "$HOME/Media/wallpapers/" -type f \( -iname "*.jpg" -o -iname "*.png" -o -iname "*.jpeg" \) | shuf -n 1)

# Point a stable symlink at the current wallpaper, so other tools (e.g. hyprlock) can follow it
ln -sf "$WALLPAPER" "$HOME/.cache/current_wallpaper"

# Set wallpaper with transition
TRANSITION_DURATION=2
awww img "$WALLPAPER" \
  --transition-type any \
  --transition-fps 180 \
  --transition-duration "$TRANSITION_DURATION" \
  --transition-pos "$(hyprctl cursorpos)"

# Regenerate colorscheme from the new wallpaper only after the wallpaper
# transition finishes, so the recolor doesn't clash with the animation.
(
  sleep "$TRANSITION_DURATION"
  wallust run "$WALLPAPER"
) &
disown

