{ ... }:
{
  flake.modules.nixos.cli = { pkgs, ... }: {
    environment.systemPackages = [ pkgs.vim ];
  };

  flake.modules.darwin.cli = { pkgs, ... }: {
    environment.systemPackages = [ pkgs.vim ];
  };

  flake.modules.homeManager.cli = { pkgs, ... }: {
    home.packages = with pkgs; [
      chezmoi
      fzy
      git
      gitui
      git-lfs
      gh
      zsh
      jujutsu
      mr
      luajitPackages.luarocks
      direnv
      devenv
      mise
      nodejs
      ruby
      exercism
      yq-go
    ];

    programs.bat.enable = true;
    programs.eza.enable = true;
    programs.fzf.enable = true;
    programs.jq.enable = true;
    programs.ripgrep.enable = true;
    programs.fd.enable = true;
    programs.lazygit.enable = true;
  };
}

