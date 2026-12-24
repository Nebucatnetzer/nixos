{ pkgs, ... }:
{
  programs.firefox = {
    enable = true;
    languagePacks = [
      "en-GB"
      "de"
    ];
    nativeMessagingHosts.packages = [
      pkgs.kdePackages.plasma-browser-integration
      pkgs.ff2mpv
    ];
    preferences = {
      "browser.aboutConfig.showWarning" = false; # Warning when opening about:config
      "network.offline-mirrors-connectivity" = true; # No network link means offline mode, so restored tabs load from the cache
      "browser.cache.disk.smart_size.enabled" = false; # Use the fixed size below, not the automatic max of 1 GiB
      "browser.cache.disk.capacity" = 4194304; # 4 GiB in KiB, keeps pages of old tabs cached longer
      "browser.contentblocking.category" = "strict"; # Strong content blocking
      "browser.disableResetPrompt" = true; # "Looks like you haven't started Firefox in a while."
      "browser.ml.chat.enabled" = false; # Disable ChatGPT
      "browser.newtabpage.activity-stream.feeds.topsites" = true; # I like to see my top sites
      "browser.newtabpage.activity-stream.section.highlights.includeVisited" = false;
      "browser.newtabpage.activity-stream.showSponsoredTopSites" = false; # Hide advertising
      "browser.newtabpage.activity-stream.topSitesRows" = 4;
      "browser.onboarding.enabled" = false; # "New to Firefox? Let's get started!" tour
      "browser.shell.checkDefaultBrowser" = false; # Don't check if Firefox is the default, we know it is.
      "browser.startup.couldRestoreSession.count" = 2; # Restore tabs on start
      "browser.tabs.warnOnClose" = true;
      "browser.urlbar.showSearchSuggestionsFirst" = false; # Show history results before internet search
      "extensions.pocket.enabled" = false;
      "media.webrtc.camera.allow-pipewire" = true;
      "services.sync.engine.passwords" = false; # Don't ask for passwords
      "widget.use-xdg-desktop-portal.file-picker" = 1;
    };
    policies = {
      ExtensionSettings = {
        "uBlock0@raymondhill.net" = {
          install_url = "https://addons.mozilla.org/firefox/downloads/latest/ublock-origin/latest.xpi";
          installation_mode = "force_installed";
        };
      };
      "3rdparty".Extensions."uBlock0@raymondhill.net" = {
        toOverwrite.filters = [
          # Block YouTube video and audio streams; thumbnails come from i.ytimg.com.
          "||googlevideo.com^"

          "! 2 Apr 2025 https://www.woz.ch"
          "www.woz.ch##.wozwall__expanded"
        ];
      };
    };
  };

  environment.sessionVariables = {
    DEFAULT_BROWSER = "${pkgs.firefox}/bin/firefox";
  };
}
