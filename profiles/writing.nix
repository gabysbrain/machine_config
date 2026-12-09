{ config, pkgs, ... }:

let
  pancritic = pkgs.callPackage ../pkgs/pancritic { };
in
{
  home.packages = with pkgs; [
    gnumake
    texliveSmall
    bibtool
    pandoc
    #haskellPackages.pandoc-citeproc
    #haskellPackages.pandoc-crossref
    pancritic
    #odpdown
    pdftk
    graphviz

    #zotero # reference manager
    jabref # reference manager
  ];

  /*
  fonts.packages = with pkgs; [
    montserrat
    raleway
    oxygenfonts
    google-fonts
  ];
  */
}
