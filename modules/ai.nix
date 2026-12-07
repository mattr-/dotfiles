{ ... }:
{
  flake.modules.homeManager.ai = { pkgs, config, lib, ... }: {
    config = lib.mkIf config.ai.enable {
      home.packages = with pkgs.llm-agents; [
        herdr
        herdr-app
        herdr-core
        plannotator
        claude-code
        copilot-cli
        pi
      ];
    };
  };
}
