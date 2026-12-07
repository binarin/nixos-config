{ self, inputs, ... }:
{
  flake.nixosModules.ai-tools =
    { ... }:
    {
      key = "nixos-config.modules.nixos.ai-tools";
      # nixpkgs.overlays = [
      #   inputs.common.inputs.llm-agents.overlays.shared-nixpkgs
      # ];
    };

  flake.homeModules.ai-tools =
    {
      inputs',
      pkgs,
      config,
      lib,
      osConfig,
      ...
    }:
    {
      key = "nixos-config.modules.home.ai-tools";

      imports = [
        self.homeModules.impermanence
        inputs.common.homeModules.claude-completion
        self.homeModules.claude-code
        self.homeModules.codex
        self.homeModules.pi-coding-agent
      ];

      home.localCheckoutLinks.files = {
        ".pi/agent/models.json" = {
          checkout = "nixos-config";
          source = "files/pi-agent/models.json";
          fallback = self.lib.self.file "pi-agent/models.json";
        };
        ".pi/agent/keybindings.json" = {
          checkout = "nixos-config";
          source = "files/pi-agent/keybindings.json";
          fallback = self.lib.self.file "pi-agent/keybindings.json";
        };
        # pi-subagents: timeoutMs is the run deadline when a launch sets none
        # (4 h instead of the 30 min default). control.activeNoticeAfterMs is how
        # long a tool such as bash may stay open before the child raises an
        # attention notice (30 min instead of 4 min).
        ".pi/agent/extensions/subagent/config.json" = {
          checkout = "nixos-config";
          source = "files/pi-agent/extensions/subagent/config.json";
          fallback = self.lib.self.file "pi-agent/extensions/subagent/config.json";
        };
      };

      home.sessionVariables = {
        # PI_CODING_AGENT_DIR = "${config.home.homeDirectory}/personal-workspace/my-pi/.pi/agent";
        # ANTHROPIC_API_KEY = "-";
        # ANTHROPIC_BASE_URL = "http://aperture.lynx-lizard.ts.net";
        # ANTHROPIC_DEFAULT_HAIKU_MODEL = "deepseek/deepseek-v4-flash";
        # ANTHROPIC_DEFAULT_SONNET_MODEL = "deepseek/deepseek-v4-pro[1m]";
        # ANTHROPIC_DEFAULT_OPUS_MODEL = "z-ai-coding-plan/glm-5.2[1m]";
        # CLAUDE_CODE_AUTO_COMPACT_WINDOW = "1000000";
        # CLAUDE_CODE_DISABLE_NONESSENTIAL_TRAFFIC = "1";
        # API_TIMEOUT_MS = "3000000";
      };

      impermanence.persist-files = [
        ".claude.json"
      ];

      impermanence.persist-directories = [
        ".claude"
        ".pi"
      ];
    };
}
