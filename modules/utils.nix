{ ... }:
{
  flake.modules.nixos.utils = { pkgs, ... }: {
    environment.systemPackages = with pkgs; [
      file
      pciutils
      scowl
      unzip
      usbutils
      zip
    ];

    environment.wordlist.enable = true;
  };

  flake.modules.homeManager.utils = { pkgs, ... }: {
    home.packages = with pkgs; [
      bc
    ];
  };
}
