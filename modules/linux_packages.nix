{ pkgs, ... }:

with pkgs;
[
  gnumake
  # 'pinentry' has been removed. Pick an appropriate variant like 'pinentry-curses' or 'pinentry-gnome3'
  pinentry-gnome3

  killall
  pavucontrol
  wifish
  mpv-unwrapped
  brightnessctl
]
