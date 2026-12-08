{pkgs ? import <nixpkgs>}:
#with import <nixpkgs> {};

pkgs.writeShellApplication { 
  name = "agg";

  runtimeInputs = with pkgs; [
    ripgrep
    fzf
  ];

  text = builtins.readFile ./agg;
}

