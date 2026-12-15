{ inputs, self, ... }:
{
  # The pi agent's settings, linked from this checkout. Goes beside common's
  # ai-tools.
  flake.homeModules.pi-agent-config =
    {
      config,
      lib,
      pkgs,
      ...
    }:
    let
      # pi-web-access resolves a "!" key source by running it; the keys stay
      # in pi's auth.json (/login). -e fails on a missing key instead of
      # sending "null".
      authJsonKey =
        provider:
        "!${lib.getExe pkgs.jq} -er .${provider}.key ${lib.escapeShellArg "${config.home.homeDirectory}/.pi/agent/auth.json"}";
    in
    {
      key = "nixos-config.modules.home.pi-agent-config";

      # Declares swanLake.pi.agentJsonOverrides.
      imports = [ inputs.common.homeModules.pi-coding-agent ];

      # pi-web-access's search providers. The file stays writable for
      # /curator; a saved provider would override searchRouting, so it is
      # deleted. A missing key fails as "credential", which routing does not
      # fall back on, so deepseek, whose key may be absent, goes last.
      swanLake.pi.agentJsonOverrides."web-search.json" = {
        overrides = {
          webSearch.allowedProviders = [
            "openai"
            "deepseek"
            "zai"
          ];
          searchRouting = {
            providers = [
              "openai"
              "zai"
              "deepseek"
            ];
            fallbackOn = [
              "transient"
              "quota"
              "network"
              "empty"
            ];
          };
          deepseekApiKey = authJsonKey "deepseek";
          zaiApiKey = authJsonKey "zai";
        };
        delete = [
          "provider"
          "searchProvider"
        ];
      };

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
    };
}
