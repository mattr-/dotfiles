{ ... }:
{
  flake.modules.nixos.developer = { config, lib, pkgs, ... }:
    let
      ghostscript = if config.gui.enable then pkgs.ghostscript
        else pkgs.ghostscript_headless;
      emacs = if config.gui.enable then pkgs.emacs-unstable-pgtk
        else pkgs.emacs-unstable-nox;
    in
    {
      environment.systemPackages = [
        ghostscript
        emacs
      ] ++ lib.optionals config.gui.enable (with pkgs; [
        ghostty
        wezterm
        anki
        quickshell
      ]);
    };

  flake.modules.homeManager.developer = { pkgs, ... }: {
    home.packages = with pkgs; [
      gnumake
      automake
      autoconf
      stdenv.cc
      shellcheck
      diff-so-fancy
      delta
      tmux

      imagemagick

      tectonic
      mermaid-cli
      ast-grep
      tree-sitter
    ];
  };
}

