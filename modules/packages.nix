{ pkgs }:

with pkgs;
[
  # Nix builds of curl/openssl so the shell does not fall back to Apple's
  # SecureTransport trust store (eMudhra intermediate CA compromise, 2026-10).
  curl
  openssl
  clang
  coreutils-prefixed
  moreutils

  #ffmpeg
  less
  gifsicle
  graphviz
  htop
  nix-prefetch-git
  cachix
  # sass
  tree
  # broot
  wget
  #unrar
  unzip
  graphviz
  plantuml
  xclip
  (pass.override { gnupg = gnupg_25_experimental; })
  zlib
  pigz
  shellcheck
  entr

  pass-git-helper
  gh
  git-crypt

  #hledger
  #ranger
  dust
  nixpkgs-fmt
  nix-tree
  nix-diff
  nix-update
  # nix-du
  lazygit
  gron
  keychain

  # devenv
  # eukleides
  #mu
  #offlineimap
  #notmuch
  # qutebrowser
  # productivity
  pandoc

  # difftastic
  autojump
  # gap
  #shellcheck
  fontconfig
  #kubectl
  # vhs
  # csvkit
  # dmenu
  #gum

  # TODO move to a modules
  # inkscape-with-extensions
  # ghostscript
  # djvu2pdf
  dig
  just
  pkg-config
  protobuf
  sioyek

  nix-prefetch-github
  poppler-utils
  internetarchive
  yt-dlp
  # racket
  # open-interpreter
  # reiryoku-firmware
  # reiryoku-flash
]
