# System-wide Chromium policies and Plasma Browser Integration for `nova`.
#
# Ungoogled Chromium stays a clean compatibility fallback alongside Firefox
# Nightly: managed policies cover settings Chromium prohibits at recommended
# level (Kagi search, site-search shortcuts, privacy/AI disablement, Bitwarden
# password ownership, spellcheck, and DoH), while recommended policies mirror
# Firefox's UI and HTTPS defaults so the user can toggle them in Settings.
# Note: NixOS's `programs.chromium` module writes only `/etc/chromium/` policy
# and native-messaging files and installs no browser package.
{...}: let
  browserSigninDisabled = 0;
  genAiDisabled = 2;
  restoreOnStartupLastSession = 1;

  siteSearch = name: shortcut: url: {
    inherit name shortcut url;
    # Chromium M139+ lets users edit or disable managed site-search entries
    # when `allow_user_override` is true (Chromium 159 ships on nova).
    allow_user_override = true;
  };
in {
  programs.chromium = {
    enable = true;
    enablePlasmaBrowserIntegration = true;
    defaultSearchProviderEnabled = true;
    defaultSearchProviderSearchURL = "https://kagi.com/search?q={searchTerms}";

    extraOpts = {
      DefaultSearchProviderName = "Kagi";
      DefaultSearchProviderKeyword = "k";

      BrowserSignin = browserSigninDisabled;
      SyncDisabled = true;
      MetricsReportingEnabled = false;
      UrlKeyedAnonymizedDataCollectionEnabled = false;

      PasswordManagerEnabled = false;
      AutofillAddressEnabled = false;
      AutofillCreditCardEnabled = false;
      SearchSuggestEnabled = false;
      TranslateEnabled = false;

      GenAiDefaultSettings = genAiDisabled;
      BackgroundModeEnabled = false;
      BrowserLabsEnabled = false;
      ShoppingListEnabled = false;
      PrivacySandboxPromptEnabled = false;
      PrivacySandboxAdTopicsEnabled = false;
      PrivacySandboxSiteEnabledAdsEnabled = false;
      PrivacySandboxAdMeasurementEnabled = false;

      # Chromium marks SpellcheckEnabled, SpellcheckLanguage, and
      # DnsOverHttpsMode `can_be_recommended: false`. SpellcheckLanguage
      # depends on Home Manager deploying the matching `.bdic` dictionary
      # (`desktop-apps/chromium.nix`), cross-checked in `nixos/check.nix`.
      SpellcheckEnabled = true;
      SpellcheckLanguage = ["en-US"];
      DnsOverHttpsMode = "automatic";
      ExternalProtocolDialogShowAlwaysOpenCheckbox = true;

      # Chromium's `SiteSearchPolicyHandler` sets `RECOMMENDED_PROHIBITED`, so
      # shortcuts must live in managed `extraOpts`, stay unique
      # case-insensitively, and avoid colliding with `DefaultSearchProviderKeyword`.
      # Hand-synced with Firefox Nightly's bookmark keywords outside this repo.
      SiteSearchSettings = [
        # Kernel & Linux
        (siteSearch "Elixir Linux Kernel" "elixir" "https://elixir.bootlin.com/linux/latest/A/ident/{searchTerms}")
        (siteSearch "Linux Kernel Docs" "kernel" "https://docs.kernel.org/search.html?q={searchTerms}")
        (siteSearch "lore.kernel.org" "lore" "https://lore.kernel.org/all/?q={searchTerms}")
        (siteSearch "Linux Man Pages" "man" "https://man.archlinux.org/search?q={searchTerms}")

        # NixOS & Dev
        (siteSearch "NixOS Packages" "nixpkgs" "https://search.nixos.org/packages?channel=unstable&query={searchTerms}")
        (siteSearch "NixOS Options (26.11)" "nixopts" "https://search.nixos.org/options?channel=26.11&query={searchTerms}")
        (siteSearch "Home Manager Options" "hm" "https://home-manager-options.extranix.com/?query={searchTerms}&release=master")
        (siteSearch "NixOS Wiki" "nixwiki" "https://wiki.nixos.org/w/index.php?search={searchTerms}")
        (siteSearch "Arch Wiki" "archwiki" "https://wiki.archlinux.org/index.php?search={searchTerms}")
        (siteSearch "GitHub" "gh" "https://github.com/search?q={searchTerms}")
        (siteSearch "Hacker News Algolia" "hn" "https://hn.algolia.com/?q={searchTerms}")
        (siteSearch "MDN Web Docs" "mdn" "https://developer.mozilla.org/en-US/search?q={searchTerms}")

        # Languages & Daily
        (siteSearch "Google Translate" "gt" "https://translate.google.com/?sl=auto&tl=en&text={searchTerms}&op=translate")
        (siteSearch "Wiktionary" "wikt" "https://en.wiktionary.org/wiki/Special:Search?search={searchTerms}")
        (siteSearch "CantoDict" "canto" "https://cantonese.sheik.co.uk/dictionary/search/?searchtype=1&text={searchTerms}")
        (siteSearch "Words.hk" "wordshk" "https://words.hk/zidin/{searchTerms}")
        (siteSearch "Google Maps" "maps" "https://www.google.com/maps/search/{searchTerms}")
        (siteSearch "Box" "box" "https://app.box.com/folder/0/search?query={searchTerms}")

        # General search aliases matching Firefox Nightly
        (siteSearch "Google" "g" "https://www.google.com/search?q={searchTerms}")
        (siteSearch "DuckDuckGo" "d" "https://duckduckgo.com/?q={searchTerms}")
        (siteSearch "Wikipedia" "w" "https://en.wikipedia.org/wiki/Special:Search?search={searchTerms}")
        (siteSearch "Wikibooks" "wb" "https://en.wikibooks.org/wiki/Special:Search?search={searchTerms}")
        (siteSearch "Wolfram|Alpha" "wa" "https://www.wolframalpha.com/input?i={searchTerms}")
        (siteSearch "YouTube" "yt" "https://www.youtube.com/results?search_query={searchTerms}")
        (siteSearch "Old Reddit" "r" "https://old.reddit.com/search?q={searchTerms}")
      ];
    };

    # Leave `DefaultDownloadDirectory` unset: Chromium defaults to XDG
    # `~/Downloads`, and Linux's `policy_path_parser_linux.cc` expands only
    # `${user_name}` and `${machine_name}` (never `${user_home}`).
    extraOptsRecommended = {
      RestoreOnStartup = restoreOnStartupLastSession;
      BookmarkBarEnabled = true;
      ShowHomeButton = false;
      HomepageLocation = "about:blank";
      HomepageIsNewTabPage = false;
      NewTabPageLocation = "about:blank";
      HttpsOnlyMode = "force_enabled";
    };
  };
}
