{
  config,
  inputs,
  lib,
  unstable-pkgs,
  ...
}:
let
  autheliaNginx = import "${inputs.self}/modules/services/authelia/nginx.nix";
  botBlockRegex = import "${inputs.self}/lib/nginx-bot-block.nix";
  denyPrivateNetworks = import "${inputs.self}/lib/deny-private-networks.nix";
  searxngEnv = config.age.secrets.searxngEnv.path;
in
{
  imports = [
    "${inputs.self}/modules/services/authelia"
    inputs.meta-search.nixosModules.default
  ];
  age.secrets.searxngEnv = {
    file = "${inputs.self}/scrts/searxng_env.age";
    mode = "640";
    owner = "root";
    group = config.systemd.services.searx.serviceConfig.Group;
  };
  age.secrets.zweiliSearchEnv.file = "${inputs.self}/scrts/zweili_search_env.age";
  systemd.services.searx.serviceConfig = denyPrivateNetworks;
  systemd.services.zweili-search.serviceConfig = denyPrivateNetworks;
  systemd.services.zweili-search-setup.serviceConfig = denyPrivateNetworks;
  services = {
    authelia.instances.${autheliaNginx.instance}.settings.access_control.rules = [
      {
        domain = [
          "search.zweili.org"
          "searxng.zweili.org"
        ];
        policy = "two_factor";
        subject = [
          "group:admin"
          "user:andreas"
        ];
      }
    ];
    zweili-search = {
      enable = true;
      domain = "search.zweili.org";
      environmentFile = config.age.secrets.zweiliSearchEnv.path;
    };
    nginx = {
      enable = true;
      virtualHosts = {
        "search.zweili.org" = lib.mkMerge [
          autheliaNginx.protectVirtualHost
          {
            enableACME = true;
            forceSSL = true;
            locations."/" = {
              proxyPass = "http://127.0.0.1:8000";
              proxyWebsockets = true; # needed if you need to use WebSocket
            };
            extraConfig = ''
              if ($http_user_agent ~* "${botBlockRegex}") { return 403; }
            '';
          }
        ];
        "searxng.zweili.org" = lib.mkMerge [
          autheliaNginx.protectVirtualHost
          {
            enableACME = true;
            forceSSL = true;
            locations."/" = {
              proxyPass = "http://127.0.0.1:${toString config.services.searx.settings.server.port}";
              proxyWebsockets = true; # needed if you need to use WebSocket
            };
            # Browsers fetch this without credentials when they add the search engine.
            locations."= /opensearch.xml" = {
              proxyPass = "http://127.0.0.1:${toString config.services.searx.settings.server.port}";
              extraConfig = ''
                auth_request off;
              '';
            };
            extraConfig = ''
              if ($http_user_agent ~* "${botBlockRegex}") { return 403; }
            '';
          }
        ];
      };
    };
    searx = {
      enable = true;
      environmentFile = searxngEnv;
      faviconsSettings = {
        favicons = {
          cfg_schema = 1;
          cache = {
            db_url = "/var/cache/searx/faviconcache.db";
            HOLD_TIME = 5184000;
            LIMIT_TOTAL_BYTES = 2147483648;
            BLOB_MAX_BYTES = 40960;
            MAINTENANCE_MODE = "auto";
            MAINTENANCE_PERIOD = 600;
          };
        };
      };
      package = unstable-pkgs.searxng;
      # https://github.com/searxng/searxng/blob/master/searx/settings.yml
      settings = {
        use_default_settings = true;
        engines = [
          {
            name = "mojeek";
            engine = "mojeek";
            shortcut = "mjk";
            disabled = false;
            inactive = false;
          }
          {
            name = "yacy";
            engine = "yacy";
            shortcut = "ya";
            # The port must match modules/services/yacy.
            base_url = "http://127.0.0.1:8091";
            enable_http = true;
            search_mode = "local";
            disabled = false;
          }
          {
            name = "yandex";
            engine = "yandex";
            categories = "general";
            search_type = "web";
            shortcut = "yd";
            disabled = true;
            inactive = false;
          }
          {
            name = "yandex images";
            engine = "yandex";
            categories = "images";
            search_type = "images";
            shortcut = "ydi";
            disabled = true;
            inactive = false;
          }
        ];
        search = {
          autocomplete = "google";
          default_lang = "en";
          favicon_resolver = "duckduckgo";
          languages = [
            "de-CH"
            "en"
          ];
        };
        server = {
          base_url = "https://searxng.zweili.org";
          bind_address = "127.0.0.1";
          image_proxy = true;
          method = "GET";
          port = 8081;
          public_instance = false;
        };
        ui = {
          hotkeys = "vim";
          query_in_title = true;
          results_on_new_tab = false;
          url_formatting = "full";
        };

        # Plugin configs
        hostnames = {
          high_priority = [
            ''(.*\.)?wiki.nixos.org''
            ''(.*\.)?nix.dev''
            ''(.*\.)?reddit.com''
            ''(.*\.)?wikipedia.org$''
          ];
          low_priority = [
            ''(.*\.)?medium.com''
          ];
          remove = [
            "search.nixos.org"
            ''(.*\.)?nixos.wiki''
          ];
        };
      };
    };
  };
}
