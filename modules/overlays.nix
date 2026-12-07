{ inputs, ... }:
let
  overlays = [
    inputs.emacs-overlay.overlays.emacs
    inputs.llm-agents.overlays.shared-nixpkgs
  ];
in
{
  flake.overlays.default =
    inputs.nixpkgs.lib.composeManyExtensions overlays;

  flake.modules.nixos.overlays = {
    nixpkgs.overlays = overlays;
  };

  flake.modules.darwin.overlays = {
    nixpkgs.overlays = overlays;
  };
}
