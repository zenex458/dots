{
  lib,
  config,
  pkgs,
  ...
}:
let
  engineset = {
    "bing".metaData.hidden = true;
    "google".metaData.hidden = true;
    "amazon.co.uk".metaData.hidden = true;
    "ebay-uk".metaData.hidden = true;
    "perplexity".metaData.hidden = true;
    "noaiduckduckgo" = {
      name = "noaiduckduckgo";
      urls = [ { template = "https://noai.duckduckgo.com/?q={searchTerms}&noai=1"; } ];
      iconMapObj."16" = "https://noai.duckduckgo.com/favicon.ico";
      definedAliases = [ "@ddg" ];
    };
  };

  # todo: make `eng' have a default value
  sharedsearch = eng: {
    engines = eng;
    force = true;
    default = "noaiduckduckgo";
  };

  settingsset = {
    "accessibility.force_disabled" = 1;
    "app.normandy.api_url" = "";
    "app.normandy.enabled" = false;
    "app.shield.optoutstudies.enabled" = false;
    "beacon.enabled" = false;
    "breakpad.reportURL" = "";
    "browser.cache.disk.enable" = false;
    "browser.cache.memory.capacity" = -1;
    "browser.cache.memory.enable" = true;
    "browser.casting.enabled" = false;
    "browser.compactmode.show" = true;
    "browser.crashReports.unsubmittedCheck.autoSubmit2" = false;
    "browser.discovery.enabled" = false;
    "browser.download.always_ask_before_handling_new_types" = true;
    "browser.download.useDownloadDir" = false;
    "browser.download.viewableInternally.enabledTypes" = "";
    "browser.formfill.enable" = false;
    "browser.link.open_newwindow" = 3;
    "browser.ml.chat.enabled" = false;
    "browser.ml.chat.menu" = false;
    "browser.ml.chat.page" = false;
    "browser.ml.chat.provider" = "";
    "browser.ml.chat.shortcuts" = false;
    "browser.ml.chat.sidebar" = false;
    "browser.ml.enable" = false;
    "browser.ml.linkPreview.enabled" = false;
    "browser.ml.linkPreview.option" = false;
    "browser.ml.modelHubRootUrl" = "";
    "browser.newtabpage.activity-stream.asrouter.userprefs.cfr.addons" = false;
    "browser.newtabpage.activity-stream.asrouter.userprefs.cfr.features" = false;
    "browser.newtabpage.activity-stream.default.sites" = "";
    "browser.newtabpage.activity-stream.feeds.telemetry" = false;
    "browser.newtabpage.activity-stream.showSponsored" = false;
    "browser.newtabpage.activity-stream.showSponsoredTopSites" = false;
    "browser.newtabpage.activity-stream.telemetry" = false;
    "browser.newtabpage.enabled" = false;
    "browser.ping-centre.telemetry" = false;
    "browser.preferences.experimental" = false;
    "browser.preferences.moreFromMozilla" = false;
    "browser.search.isUS" = false;
    "browser.search.region" = "GB";
    "browser.search.suggest.enabled" = false;
    "browser.shell.shortcutFavicons" = true;
    "browser.shopping.experience2023.enabled" = false;
    "browser.startup.blankWindow" = true;
    "browser.startup.homepage" = "about:blank";
    "browser.startup.homepage_override.mstone" = "ignore";
    "browser.startup.page" = "about:blank";
    "browser.tabs.crashReporting.sendReport" = false;
    "browser.tabs.firefox-view" = false;
    "browser.tabs.firefox-view-newIcon" = false;
    "browser.tabs.firefox-view-next" = false;
    "browser.tabs.hoverPreview.enabled" = false;
    "browser.tabs.inTitlebar" = 0;
    "browser.translations.enable" = true;
    "browser.uidensity" = 1;
    "browser.urlbar.quicksuggest.enabled" = false;
    "browser.urlbar.suggest.bookmark" = true;
    "browser.urlbar.suggest.engines" = false;
    "browser.urlbar.suggest.openpage" = true;
    "browser.urlbar.suggest.quickactions" = false;
    "browser.urlbar.suggest.recentsearches" = false;
    "browser.urlbar.suggest.searches" = false;
    "browser.urlbar.suggest.topsites" = false;
    "browser.urlbar.trimURLs" = false;
    "captivedetect.canonicalURL" = "";
    "datareporting.healthreport.uploadEnabled" = false;
    "datareporting.policy.dataSubmissionEnabled" = false;
    "datareporting.sessions.current.clean" = true;
    "devtools.onboarding.telemetry.logged" = false;
    "distribution.searchplugins.defaultLocale" = "en-GB";
    "dom.security.https_only_mode" = true;
    "dom.security.https_only_mode_ever_enabled" = true;
    "extensions.formautofill.addresses.enabled" = false;
    "extensions.formautofill.available" = "off";
    "extensions.formautofill.creditCards.available" = false;
    "extensions.formautofill.creditCards.enabled" = false;
    "extensions.formautofill.heuristics.enabled" = false;
    "extensions.getAddons.showPane" = false;
    "extensions.htmlaboutaddons.recommendations.enabled" = false;
    "extensions.pocket.enabled" = false;
    "extensions.screenshots.disabled" = true;
    "general.smoothScroll" = false;
    "identity.fxaccounts.enabled" = false;
    "intl.accept_languages" = "en-GB, en";
    "intl.regional_prefs.use_os_locales" = true;
    "keyword.enabled" = true;
    "media.eme.enabled" = true;
    "media.hardwaremediakeys.enabled" = false;
    "media.videocontrols.picture-in-picture.enabled" = false;
    "media.videocontrols.picture-in-picture.video-toggle.enabled" = false;
    "network.captive-portal-service.enabled" = false;
    "network.connectivity-service.enabled" = false;
    "permissions.default.geo" = 2;
    "permissions.memory_only" = true;
    "privacy.clearHistory.siteSettings" = true;
    "privacy.clearOnShutdown.cache" = true;
    "privacy.clearOnShutdown.cookies" = true;
    "privacy.clearOnShutdown.downloads" = true;
    "privacy.clearOnShutdown.formdata" = true;
    "privacy.clearOnShutdown.offlineApps" = true;
    "privacy.clearOnShutdown.sessions" = true;
    "privacy.clearOnShutdown.siteSettings" = true;
    "privacy.clearOnShutdown_v2.siteSettings" = true;
    "privacy.clearSiteData.siteSettings" = true;
    "privacy.cpd.history" = true;
    "privacy.cpd.siteSettings" = true;
    "privacy.sanitize.sanitizeOnShutdown" = true;
    "reader.parse-on-load.enabled" = false;
    "sidebar.animation.duration-ms" = 200;
    "sidebar.animation.enabled" = false;
    "sidebar.animation.expand-on-hover.duration-ms" = 400;
    "sidebar.backupState" =
      "{\"panelOpen\":false,\"launcherWidth\":50,\"launcherExpanded\":false,\"launcherVisible\":true}";
    "sidebar.expandOnHover" = false;
    "sidebar.main.tools" = "history,bookmarks";
    "sidebar.new-sidebar.has-used" = true;
    "sidebar.old-sidebar.has-used" = false;
    "sidebar.position_start" = true;
    "sidebar.revamp" = true;
    "sidebar.revamp.defaultLauncherVisible" = true;
    "sidebar.revamp.round-content-area" = false;
    "sidebar.verticalTabs" = true;
    "sidebar.visibility" = "always-show";
    "signon.autofillForms" = false;
    "signon.management.page.breach-alerts.enabled" = false;
    "signon.rememberSignons" = false;
    "toolkit.cosmeticAnimations.enabled" = false;
    "toolkit.coverage.endpoint.base" = "";
    "toolkit.coverage.opt-out" = true;
    "toolkit.legacyUserProfileCustomizations.stylesheets" = true;
    "toolkit.telemetry.archive.enabled" = false;
    "toolkit.telemetry.bhrPing.enabled" = false;
    "toolkit.telemetry.coverage.opt-out" = true;
    "toolkit.telemetry.enabled" = false;
    "toolkit.telemetry.firstShutdownPing.enabled" = false;
    "toolkit.telemetry.hybridContent.enabled" = false;
    "toolkit.telemetry.newProfilePing.enabled" = false;
    "toolkit.telemetry.reportingpolicy.firstRun" = false;
    "toolkit.telemetry.server" = "data: =";
    "toolkit.telemetry.shutdownPingSender.enabled" = false;
    "toolkit.telemetry.unified" = false;
    "toolkit.telemetry.updatePing.enabled" = false;
    "webgl.disabled" = false;
  };
in
{
  programs.firefox = {
    enable = true;
    configPath = "${config.xdg.configHome}/mozilla/firefox";
    policies = {
      languagePacks = [ "en-GB" ];
      AutofillCreditCardEnabled = false;
      AppAutoUpdate = false;
      BackgroundAppUpdate = false;
      DisableFirefoxAccounts = true;
      DisableFirefoxScreenshots = true;
      DisableFirefoxStudies = true;
      DisableMasterPasswordCreation = true;
      DisablePasswordReveal = true;
      DontCheckDefaultBrowser = true;
      DisablePocket = true;
      DisableSetDesktopBackground = true;
      DisableTelemetry = true;
      OfferToSaveLogins = false;
      OfferToSaveLoginsDefault = false;
      PasswordManagerEnabled = false;
      NoDefaultBookmarks = true;
      PDFjs = false;
      GenerativeAI = {
        Chatbot = false;
        LinkPreviews = false;
        TabGroups = false;
      };
      FirefoxHome = {
        "Search" = false;
        "TopSites" = false;
        "SponsoredTopSites" = false;
        "Highlights" = false;
        "Pocket" = false;
        "Stories" = false;
        "SponsoredPocket" = false;
        "SponsoredStories" = false;
        "Snippets" = false;
        "Locked" = true;
      };
      Sync = {
        "Addons" = false;
        "Addresses" = false;
        "Bookmarks" = false;
        "Enabled" = false;
        "History" = false;
        "Locked" = true;
        "OpenTabs" = false;
        "Passwords" = false;
        "PaymentMethods" = false;
        "Settings" = false;
      };
      UserMessaging = {
        "ExtensionRecommendations" = false;
        "FeatureRecommendations" = false;
        "UrlbarInterventions" = false;
        "SkipOnboarding" = true;
        "MoreFromMozilla" = false;
        "FirefoxLabs" = false;
        "Locked" = true;
      };

      ExtensionSettings =
        let
          moz = short: "https://addons.mozilla.org/firefox/downloads/latest/${short}/latest.xpi";
        in
        {
          "{9b84b6b4-07c4-4b4b-ba21-394d86f6e9ee}" = {
            install_url = moz "black21";
            installation_mode = "normal_installed";
            # updates_disabled = true;
            private_browsing = true;
          };

          "{d7742d87-e61d-4b78-b8a1-b469842139fa}" = {
            install_url = moz "vimium-ff";
            installation_mode = "normal_installed";
            # updates_disabled = true;
            private_browsing = true;
          };

          "addon@darkreader.org" = {
            install_url = moz "darkreader";
            installation_mode = "normal_installed";
            # updates_disabled = true;
            private_browsing = true;
          };
          "uBlock0@raymondhill.net" = {
            install_url = moz "ublock-origin";
            installation_mode = "normal_installed";
            # updates_disabled = true;
            private_browsing = true;
          };
        };

      "3rdparty".Extensions = {
        "uBlock0@raymondhill.net".adminSettings = {
          userSettings = rec {
            uiTheme = "dark";
            uiAccentCustom = true;
            advancedUserEnabled = true;
            uiAccentCustom0 = "#bdae93";
            cloudStorageEnabled = lib.mkForce false;
            popupPanelSections = 31;
            importedLists = [
              "https://filters.adtidy.org/extension/ublock/filters/3.txt"
              "https://raw.githubusercontent.com/DandelionSprout/adfilt/master/LegitimateURLShortener.txt"
              "https://raw.githubusercontent.com/celenityy/BadBlock/pages/abp/badblock_plus.txt"
              "https://raw.githubusercontent.com/celenityy/BadBlock/pages/hardened/block-page-visibility.txt"
            ];

            externalLists = lib.concatStringsSep "\n" importedLists;
          };

          selectedFilterLists = [
            "user-filters"
            "ublock-filters"
            "ublock-badware"
            "ublock-privacy"
            "ublock-quick-fixes"
            "ublock-unbreak"
            "easylist"
            "adguard-generic"
            "easyprivacy"
            "adguard-spyware-url"
            "block-lan"
            "urlhaus-1"
            "curben-phishing"
            "plowe-0"
            "dpollock-0"
            "fanboy-cookiemonster"
            "ublock-cookies-easylist"
            "fanboy-social"
            "fanboy-thirdparty_social"
            "fanboy-ai-suggestions"
            "easylist-chat"
            "easylist-newsletters"
            "easylist-notifications"
            "easylist-annoyances"
            "adguard-mobile-app-banners"
            "adguard-other-annoyances"
            "adguard-popup-overlays"
            "adguard-widgets"
            "ublock-annoyances"
            "https://filters.adtidy.org/extension/ublock/filters/3.txt"
            "https://raw.githubusercontent.com/DandelionSprout/adfilt/master/LegitimateURLShortener.txt"
            "https://raw.githubusercontent.com/celenityy/BadBlock/pages/abp/badblock_plus.txt"
            "https://raw.githubusercontent.com/celenityy/BadBlock/pages/hardened/block-page-visibility.txt"
          ];
        };
      };
    };
    profiles = {
      personal = {
        search = {
          engines = (
            {
              "NixosPackage" = {
                urls = [
                  {
                    template = "https://search.nixos.org/packages?channel=26.11&from=0&size=50&sort=relevance&type=packages";
                    params = [
                      {
                        name = "query";
                        value = "{searchTerms}";
                      }
                    ];
                  }
                ];
                iconMapObj."16" = "${pkgs.nixos-icons}/share/icons/hicolor/scalable/apps/nix-snowflake.svg";
                definedAliases = [ "@np" ];
              };
              "NixosWiki" = {
                urls = [ { template = "https://wiki.nixos.org/w/index.php?search={searchTerms}"; } ];
                iconMapObj."16" = "${pkgs.nixos-icons}/share/icons/hicolor/scalable/apps/nix-snowflake.svg";
                definedAliases = [ "@np" ];
              };
            }
            // engineset
          );
        };
        userChrome = ./userChrome.css;
        settings = {
          "browser.urlbar.suggest.history" = false;
          "places.history.enabled" = false;
          "privacy.clearOnShutdown.history" = true;
          "privacy.clearOnShutdown_v2.formdata" = true;
          "privacy.history.custom" = true;
        }
        // settingsset;
      };
      "work" = {
        id = 1;
        search = sharedsearch engineset;
        settings = {
          "browser.urlbar.suggest.history" = true;
          "places.history.enabled" = true;
          "privacy.clearOnShutdown.history" = false;
        }
        // settingsset;
      };
      "test" = {
        id = 2;
        search = sharedsearch engineset;
      };
    };
  };
}
