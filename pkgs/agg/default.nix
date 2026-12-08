{pkgs ? import <nixpkgs>}:
#with import <nixpkgs> {};

pkgs.writeShellApplication { 
  name = "agg";

  runtimeInputs = with pkgs; [
    silver-searcher-ng
    fzf
  ];

  text = builtins.readFile ./agg;
}

