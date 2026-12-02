{ pkgs }:
pkgs.writers.writePython3Bin "onepassword-connect-heartbeat" { } (builtins.readFile ./heartbeat.py)
