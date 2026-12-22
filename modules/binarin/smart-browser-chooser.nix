{
  # This repo's routes for common's smart-browser-chooser: work sites open in
  # Chrome, everything else in firefox. Import it beside that module.
  flake.homeModules.smart-browser-chooser-local = {
    key = "nixos-config.modules.home.smart-browser-chooser-local";

    programs.smart-browser-chooser.routes.chrome = {
      # The GlobalProtect VPN client's SAML login page.
      files = [ "^file://.*GP_HTML.*\\.html$" ];
      hosts = [
        "(^|\\.)okta(\\.|$)"
        "^mail\\.google\\.com$"
        "^docs\\.google\\.com$"
        "\\.atlassian\\.net$"
        "\\.booking\\.com$"
        "\\.slack\\.com$"
        "\\.enterprise\\.slack\\.com$"
        "\\.service-now\\.com$"
        "repostat-.*\\.gitlab\\.io$"
      ];
      hostPaths = [
        "^gitlab\\.com/b......-..m"
        "^gitlab\\.com/oauth/authorize\\?client_id=790b322"
      ];
    };
  };
}
