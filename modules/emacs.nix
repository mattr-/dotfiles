{ ... }:
{
  flake.modules.nixos.emacs = { config, pkgs, ... }: {
    environment.systemPackages = [
      (if config.gui.enable then pkgs.emacs-unstable-pgtk
      else pkgs.emacs-unstable-nox)
    ];
  };

  flake.modules.darwin.emacs = { config, pkgs, ... }: {
    environment.systemPackages = [
      pkgs.emacs-unstable
    ];

    services.emacs = {
      enable = true;
      package = pkgs.emacs-unstable;
      additionalPath = [
        "/etc/profiles/per-user/${config.username}/bin"
      ];
    };

    launchd.user.agents.emacs.serviceConfig = {
      StandardOutPath = "/Users/${config.username}/Library/Logs/emacs-server.out.log";
      StandardErrorPath = "/Users/${config.username}/Library/Logs/emacs-server.err.log";
    };
  };
}
