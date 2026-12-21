{ config, ... }:
{
  modules.dev.llms = {
    agents.enable = config.modules.dev.llms.agents.extraText != "";
    proxy.enable = true;
    codex.enable = true;
    codex.agents.preamble = "";
    claude.enable = true;
    claude.agents.preamble = "";
    t3.desktop.enable = true;
  };
}
