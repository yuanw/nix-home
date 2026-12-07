{ pkgs }:
pkgs.writers.writePython3Bin "agent-cat-acp" {
  flakeIgnore = [
    "E501"
    "E203"
  ];
} (builtins.readFile ./agent-cat-acp.py)
