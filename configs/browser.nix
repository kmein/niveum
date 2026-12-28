{
  config,
  pkgs,
  lib,
  ...
}:
let
  # shops show other prices to phones. firefox sends no client hints that
  # could contradict the user agent, as chromium's would
  mobile = {
    appId = "firefox-mobile";
    width = 412;
  };
in
{
  environment.systemPackages = [
    pkgs.tor-browser
    pkgs.firefox
    (pkgs.writers.writeDashBin "firefox-mobile" ''
      exec ${lib.getExe pkgs.firefox} --name ${mobile.appId} -P mobile "$@"
    '')
  ];

  # mobile layouts go by viewport width
  niphas.niri.settings.window-rules = [
    {
      matches = [ { app-id = "^${mobile.appId}$"; } ];
      default-column-width.fixed = mobile.width;
    }
  ];

  home-manager.users.me = {
    programs.firefox = {
      # the profile stays where it is; home-manager now defaults to xdg
      configPath = ".mozilla/firefox";
      enable = true;
      profiles =
        let
          defaultSettings = {
            "beacon.enabled" = false;
            "browser.bookmarks.showMobileBookmarks" = true;
            "browser.newtab.preload" = false;
            "browser.search.isUS" = false;
            "browser.search.region" = "DE";
            "browser.send_pings" = false;
            "browser.shell.checkDefaultBrowser" = false;
            "browser.startup.homepage" = "chrome://browser/content/blanktab.html";
            "browser.uidensity" = 1;
            "browser.urlbar.placeholderName" = "Search";
            "datareporting.healthreport.service.enabled" = false;
            "datareporting.healthreport.uploadEnabled" = false;
            "datareporting.policy.dataSubmissionEnabled" = false;
            "datareporting.sessions.current.clean" = true;
            "distribution.searchplugins.defaultLocale" = "de-DE";
            "general.smoothScroll" = true;
            "identity.fxaccounts.account.device.name" = config.networking.hostName;
            # narrate offers only voices of the page's <html lang>, which readeck sets
            # to its interface language rather than the article's
            "narrate.filter-voices" = false;
            "network.cookie.cookieBehavior" = 1;
            "privacy.donottrackheader.enabled" = true;
            "privacy.trackingprotection.enabled" = true;
            "privacy.trackingprotection.pbmode.enabled" = true;
            "privacy.trackingprotection.socialtracking.enabled" = true;
            "services.sync.declinedEngines" = "passwords";
            "services.sync.engine.passwords" = false;
            "signon.autofillForms" = false;
            "signon.rememberSignons" = false;
            "toolkit.legacyUserProfileCustomizations.stylesheets" = true;
            "toolkit.telemetry.archive.enabled" = false;
            "toolkit.telemetry.bhrPing.enabled" = false;
            "toolkit.telemetry.cachedClientID" = "";
            "toolkit.telemetry.enabled" = false;
            "toolkit.telemetry.firstShutdownPing.enabled" = false;
            "toolkit.telemetry.hybridContent.enabled" = false;
            "toolkit.telemetry.newProfilePing.enabled" = false;
            "toolkit.telemetry.prompted" = 2;
            "toolkit.telemetry.rejected" = true;
            "toolkit.telemetry.server" = "";
            "toolkit.telemetry.shutdownPingSender.enabled" = false;
            "toolkit.telemetry.unified" = false;
            "toolkit.telemetry.unifiedIsOptIn" = false;
            "toolkit.telemetry.updatePing.enabled" = false;
            "ui.prefersReducedMotion" = 1;
          };
        in
        {
          default = {
            id = 0;
            isDefault = true;
            settings = defaultSettings;
          };
          mobile = {
            id = 1;
            settings =
              let
                inherit (lib.versions) major;
                version = "${major pkgs.firefox.version}.0";
              in
              defaultSettings
              // {
                "general.useragent.override" =
                  "Mozilla/5.0 (Android 15; Mobile; rv:${version}) Gecko/${version} Firefox/${version}";
                "general.platform.override" = "Linux aarch64";
                "general.oscpu.override" = "Linux aarch64";
                "dom.w3c_touch_events.enabled" = 1;
                # window.ontouchstart, which most touch detection checks
                "dom.w3c_touch_events.legacy_apis.enabled" = true;
                "dom.maxtouchpoints.testing.value" = 5;
                # (pointer: coarse) and no hover, as on a touchscreen
                "ui.primaryPointerCapabilities" = 1;
                "ui.allPointerCapabilities" = 1;
              };
          };
        };
    };
  };

  home-manager.users.me = {
    stylix.targets.firefox.profileNames = [
      "default"
      "mobile"
    ];
  };

  environment.variables.BROWSER = "firefox";
}
