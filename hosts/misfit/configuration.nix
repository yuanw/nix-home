# Edit this configuration file to define what should be installed on
# your system. Help is available in the configuration.nix(5) man page, on
# https://search.nixos.org/options and in the NixOS manual (`nixos-help`).

{
  lib,
  pkgs,
  config,
  ...
}:

{
  imports = [
    # Include the results of the hardware scan.
    # ./hardware-configuration.nix
    # "${builtins.fetchTarball "https://github.com/nix-community/disko/archive/master.tar.gz"}/module.nix"
    ./disk-config.nix
    ./arr.nix
  ];

  nixpkgs.config = {
    allowUnfreePredicate =
      pkg:
      builtins.elem (lib.getName pkg) [
        "unrar"
        "healthsave-observatory"
        "timescaledb"
        "postgresql-and-plugins"
      ];
    problems.handlers = {
      # bimmer-connected is used by home-assistant. Marked broken due to test
      # failures with Python 3.14 asyncio API changes. The overlay below disables
      # tests; this handler allows evaluation to proceed past the broken check.
      bimmer-connected.broken = "ignore";
    };
  };

  nixpkgs.overlays = [
    (_final: prev: {
      python314Packages = prev.python314Packages.overrideScope (
        _pyfinal: pyprev: {
          bimmer-connected = pyprev.bimmer-connected.overrideAttrs (_: {
            doCheck = false;
          });
        }
      );
    })
  ];

  # Smaller EFI partition than the server.nix default (10).
  boot.loader.systemd-boot.configurationLimit = 5;

  networking.hostName = "misfit";

  # Pick only one of the below networking options.
  # networking.wireless.enable = true;  # Enables wireless support via wpa_supplicant.
  networking.networkmanager.enable = true; # Easiest to use and most distros use this by default.

  # Configure network proxy if necessary
  # networking.proxy.default = "http://user:password@proxy:port/";
  # networking.proxy.noProxy = "127.0.0.1,localhost,internal.domain";
  networking.hostId = "b0dc1b84";
  # Select internationalisation properties.
  # i18n.defaultLocale = "en_US.UTF-8";
  # console = {
  #   font = "Lat2-Terminus16";
  #   keyMap = "us";
  #   useXkbConfig = true; # use xkb.options in tty.
  # };

  # Enable the X11 windowing system.
  # services.xserver.enable = true;

  services.avahi = {
    #https://github.com/georgewhewell/nixos-host/blob/329266870c2b382cc8a57bd7658e3e32752dc14c/services/home-assistant/default.nix
    # Reflect incoming mDNS requests to all allowed network interfaces.for homekit bridge
    settings.reflector.enable-reflector = true;
    openFirewall = true;

  };

  networking.firewall = {
    # Allow SSH and Caddy over Tailscale without exposing extra LAN ports.
    trustedInterfaces = [ "tailscale0" ];
    # 21063 homekit bridge; 45877 Beszel pull proxy to edge over wg-vps
    allowedTCPPorts = [
      21064
      21066
      21067
      1400
      1900
      45877
    ];
    allowedUDPPorts = [
      21064
      21066
      21067
      5353
    ]; # 5353 is for mDNS/Bonjour discovery

  };

  # Off-LAN access to *.yuanw.me and 192.168.1.0/24 via Tailscale subnet router.
  # --accept-dns=false keeps mono-gateway's .lan DNS intact for Caddy upstreams.
  # State lives in /persistSave (/var/lib/tailscale) so the Tailnet Lock-signed
  # node key survives @blank impermanence rollbacks.
  services.tailscale = {
    enable = true;
    openFirewall = true;
    useRoutingFeatures = "both";
    extraSetFlags = [
      "--advertise-routes=192.168.1.0/24"
      "--accept-dns=false"
    ];
  };

  # ─── WireGuard Ingress Tunnel to edge VPS (10.200.0.2 <-> 10.200.0.1) ───
  # Outbound tunnel punches through SaskTel double NAT; wg.edge.yuanw.me is
  # managed by Terranix (infra/edge.nix) so no raw VPS IP is hardcoded here.
  clan.core.vars.generators.wg-misfit = {
    files.private-key = { };
    files.public-key.secret = false;
    runtimeInputs = [ pkgs.wireguard-tools ];
    script = ''
      wg genkey | tee "$out/private-key" | wg pubkey > "$out/public-key"
    '';
  };

  networking.wireguard.interfaces.wg-vps =
    let
      edgeWgPubPath = ../../vars/per-machine/edge/wg-edge/public-key/value;
      edgeWgPub =
        if builtins.pathExists edgeWgPubPath then
          lib.strings.trim (builtins.readFile edgeWgPubPath)
        else
          null;
    in
    {
      ips = [ "10.200.0.2/30" ];
      privateKeyFile = config.clan.core.vars.generators.wg-misfit.files.private-key.path;
      peers = lib.optionals (edgeWgPub != null) [
        {
          publicKey = edgeWgPub;
          # Resolved via mono-gateway's /wg.edge.yuanw.me/1.1.1.1 exception
          # (managed by Terranix in infra/edge-do.nix — no raw VPS IP in git).
          endpoint = "wg.edge.yuanw.me:51820";
          allowedIPs = [ "10.200.0.1/32" ];
          persistentKeepalive = 25;
        }
      ];
    };

  # Dedicated VPS ingress listener bound ONLY to wg-vps (10.200.0.2:18080).
  # Uses 18080 (not 8080) because seeder-prerouting DNATs TCP 8080 for qBittorrent.
  # Explicitly allowlists jellyfin, aurral, and auth (Pocket ID) and aborts
  # everything else so even a compromised VPS cannot reach LAN-only vhosts.
  services.caddy.virtualHosts = {
    "http://jellyfin.yuanw.me:18080".extraConfig = ''
      bind 10.200.0.2
      reverse_proxy http://127.0.0.1:8096
    '';
    "http://aurral.yuanw.me:18080".extraConfig = ''
      bind 10.200.0.2
      reverse_proxy http://127.0.0.1:3001
    '';
    "http://auth.yuanw.me:18080".extraConfig = ''
      bind 10.200.0.2
      reverse_proxy http://127.0.0.1:1411
    '';
    "http://:18080".extraConfig = ''
      bind 10.200.0.2
      abort
    '';
  };

  systemd.services.caddy = {
    after = [ "wireguard-wg-vps.service" ];
    wants = [ "wireguard-wg-vps.service" ];
  };

  # Forward silver's Beszel hub polls (LAN -> 192.168.1.190:45877) to edge's
  # Beszel agent over wg-vps (10.200.0.1:45876). Pull-only: edge cannot
  # initiate connections back to misfit or LAN.
  systemd.sockets.beszel-edge-proxy = {
    wantedBy = [ "sockets.target" ];
    socketConfig.ListenStream = "192.168.1.190:45877";
  };
  systemd.services.beszel-edge-proxy = {
    requires = [ "beszel-edge-proxy.socket" ];
    after = [
      "beszel-edge-proxy.socket"
      "wireguard-wg-vps.service"
    ];
    serviceConfig = {
      ExecStart = "${pkgs.systemd}/lib/systemd/systemd-socket-proxyd 10.200.0.1:45876";
      DynamicUser = true;
      PrivateTmp = true;
    };
  };
  services.home-assistant = {
    enable = true;
    package = pkgs.home-assistant.override {
      packageOverrides = _self: super: {
        # Tests fail with Python 3.14 asyncio API changes. Disable until upstream fixes.
        bimmer-connected = super.bimmer-connected.overrideAttrs (_: {
          doCheck = false;
        });
      };
    };
    extraArgs = [ "--debug" ];
    extraPackages =
      python3Packages: with python3Packages; [
        isal
        gtts
        aiohomekit
        getmac
        aiohttp-fast-zlib
        pychromecast
      ];

    extraComponents = [
      # Components required to complete the onboarding
      "apple_tv"
      "application_credentials"
      "auth"
      "backup"
      "bayesian"
      "bluetooth"
      "bmw_connected_drive"
      "buienradar"
      "camera"
      "command_line"
      "conversation"
      "default_config"
      "dsmr"
      "ebusd"
      "esphome"

      "forecast_solar"
      "fritz"
      "google_translate"
      "homekit"
      "homekit_controller"
      "http"
      "ibeacon"
      "lawn_mower"
      "met"
      "mqtt"
      "my"
      "ohme"
      "openweathermap"
      "ping"

      "prometheus"
      "proximity"

      "scrape"
      "sensor"
      "shopping_list"
      "smartthings"

      "skybell"
      "sun"
      "switchbot"
      "switchbot_cloud"
      "tasmota"
      "template"
      "tplink"
      "tplink_tapo"
      "utility_meter"
      "vacuum"
      "valve"
      "zha"

      # Recommended for fast zlib compression
      # https://www.home-assistant.io/integrations/isal

    ];
    config = {
      default_config = { };
      homeassistant = {
        unit_system = "metric";
        external_url = "https://ha.yuanw.me";
        internal_url = "https://ha.yuanw.me";
      };
      http = {
        use_x_forwarded_for = true;
        trusted_proxies = [
          "127.0.0.1"
          "::1"
        ];
      };
      device_tracker = [
        {
          platform = "luci";
          host = "192.168.1.1";
          username = "!secret openwrt_admin_username";
          password = "!secret openwrt_admin_password";
          # interval_seconds = 30; # instead of 12seconds
          # consider_home = 300; # 5 minutes timeout
          # new_device_defaults = {
          #   track_new_devices = true;
          # };
        }
      ];

    };
  };
  my.caddy.services.ha.port = 8123;
  services.isponsorblocktv.enable = true;

  # Apple Watch -> HealthSave iOS app -> this API. Rootless podman units, all
  # binding loopback; the phone reaches it through the healthsave.yuanw.me
  # vhost in modules/caddy.nix. Data lives in its own ZFS dataset (see the
  # module), not in the ephemeral root that rolls back to @blank every boot.
  services.healthsave-observatory = {
    enable = true;
    envFile = config.age.secrets.healthsave-env.path;
  };

  age.secrets = {
    namecheap.file = ../../secrets/namecheap.age;
    # Bare Jellyfin API key (pass:jellyfin/apiKey) for nixflix.jellyfin.apiKey.
    # jellyfin-api-key.service injects it into /var/lib/jellyfin/data/jellyfin.db
    # under Name='nixflix' if not already present.
    jellyfin-api-key.file = ../../secrets/jellyfin-api-key.age;
    # OpenSubtitles.com credentials (pass:opensubtitles/{username,password}) for
    # nixflix.jellyfin.plugins."Open Subtitles".
    opensubtitles-username.file = ../../secrets/opensubtitles-username.age;
    opensubtitles-password.file = ../../secrets/opensubtitles-password.age;
    # nixflix (Phase 3): the whole wg-quick conf for nixflix.vpn.wgConfFile —
    # same recipients as before (host + control box), the wg-quick conf carries
    # the Device's private key inside a single file.
    mullvad-wg.file = ../../secrets/mullvad-wg.age;
    # prowlarr forms-auth password (pass:prowlarr/admin-password) and X-Api-Key
    # (pass:misfit/prowlarr/api-key).  0600 root:root: consumed by systemd as root.
    prowlarr-password.file = ../../secrets/prowlarr-password.age;
    prowlarr-api-key.file = ../../secrets/prowlarr-api-key.age;
    # NzbPlanet Newznab API key for declarative nixflix.prowlarr.config.indexers.
    nzbplanet-api-key.file = ../../secrets/nzbplanet-api-key.age;
    # SABnzbd (nixflix.usenetClients.sabnzbd) API/NZB keys, WebUI password, and Newshosting creds.
    sabnzbd-api-key.file = ../../secrets/sabnzbd-api-key.age;
    sabnzbd-nzb-key.file = ../../secrets/sabnzbd-nzb-key.age;
    sabnzbd-password.file = ../../secrets/sabnzbd-password.age;
    sabnzbd-newshosting-username.file = ../../secrets/sabnzbd-newshosting-username.age;
    sabnzbd-newshosting-password.file = ../../secrets/sabnzbd-newshosting-password.age;
    # qBittorrent plaintext for other services (pass:misfit/qbittorrent/password).
    qbittorrent-password.file = ../../secrets/qbittorrent-password.age;
    # qBittorrent WebUI PBKDF2 hash — the preStart hook in the private-repo
    # module injects it into the conf at runtime (no serverConfig _secret channel).
    qbittorrent-webui-hash.file = ../../secrets/qbittorrent-webui-hash.age;
    hass = {
      file = ../../secrets/hass.age;
      path = "${config.services.home-assistant.configDir}/secrets.yaml";
      owner = "hass";
      group = "hass";
    };
    # read only by healthsave-env.service (root), which renders the per-container
    # env files under /run/healthsave — the containers never need this file
    healthsave-env.file = ../../secrets/healthsave-env.age;

    # Bare Radarr/Sonarr/Lidarr API keys + passwords for nixflix.{radarr,sonarr,lidarr},
    # nixflix.recyclarr, and Bazarr's `_secret` LoadCredential (read as root).
    radarr-api-key.file = ../../secrets/radarr-api-key.age;
    sonarr-api-key.file = ../../secrets/sonarr-api-key.age;
    lidarr-api-key.file = ../../secrets/lidarr-api-key.age;
    radarr-password.file = ../../secrets/radarr-password.age;
    sonarr-password.file = ../../secrets/sonarr-password.age;
    lidarr-password.file = ../../secrets/lidarr-password.age;
    # slskd (nixflix.slskd) WebUI password, REST API key, and Soulseek network creds.
    slskd-password.file = ../../secrets/slskd-password.age;
    slskd-api-key.file = ../../secrets/slskd-api-key.age;
    slskd-soulseek-username.file = ../../secrets/slskd-soulseek-username.age;
    slskd-soulseek-password.file = ../../secrets/slskd-soulseek-password.age;
  };

  security.acme = {
    acceptTerms = true;
    defaults.email = "me@yuanwang.ca";

    certs."yuanw.me" = {
      group = config.services.caddy.group;
      domain = "yuanw.me";
      extraDomainNames = [
        "*.yuanw.me"

      ];
      dnsProvider = "cloudflare";
      dnsResolver = "1.1.1.1:53";
      # nixpkgs passes `--ari-disable` on its fresh-order branch but not on the
      # renew branch, which instead sends an ARI `replaces` serial Let's Encrypt
      # no longer has a record of -- every renewal then dies with 400 malformed
      # and the cert quietly expires.  Drop this when renewOpts gets the flag:
      # https://github.com/NixOS/nixpkgs/blob/master/nixos/modules/security/acme/default.nix#L329
      extraLegoRenewFlags = [ "--ari-disable" ];
      # Upstream split dnsPropagationCheck in two; the old single check was the
      # recursive one against dnsResolver, which the new option defaults to off.
      dnsRecursivePropagationCheck = true;
      #webroot = "/var/lib/acme";
      environmentFile = config.age.secrets.namecheap.path;
    };
  };

  my.caddy = {
    enable = true;
    # Remote LAN services proxied by misfit. The board's dnsmasq sends every
    # *.yuanw.me to misfit (hosts/mono-gateway/default.nix), so these are
    # LAN-only by DNS. If that ever changes, gate them: a router admin UI, a
    # Cockpit root shell, and an unauthenticated inference API must not be
    # internet-facing.
    #
    # Upstreams here must resolve via plain DNS on misfit (mDNS `.local` does
    # not — see hosts/misfit/default.nix), so use `.lan` names or static IPs.
    services = {
      # The e8450 AP answers LuCI on .2 (it gave up .1 to the Mono gateway).
      openwrt.host = "192.168.1.2";

      cockpit = {
        host = "dgx-spark.lan";
        port = 9090;
      };

      # TensorFold Zig (OpenAI-compatible API, no auth) on dgx-spark.
      tensorfold = {
        host = "dgx-spark.lan";
        port = 8888;
      };

      # AdGuard Home UI on the Mono gateway (hosts/mono-gateway/default.nix).
      agh = {
        host = "192.168.1.1";
        port = 3000;
      };

      # Homepage dashboard running on silver (hosts/silver/configuration.nix).
      homepage = {
        host = "silver.lan";
        port = 8082;
      };

      # Uptime Kuma running on silver (hosts/silver/configuration.nix).
      uptime-kuma = {
        host = "silver.lan";
        port = 3001;
      };

      # Beszel hub running on silver (hosts/silver/configuration.nix).
      beszel = {
        host = "silver.lan";
        port = 8090;
      };

      # Scrutiny hub running on silver (hosts/silver/configuration.nix).
      scrutiny = {
        host = "silver.lan";
        port = 8080;
      };

      # Clan monitoring stack (Mimir + Loki + Grafana) behind silver's nginx.
      monitoring = {
        host = "silver.lan";
        port = 80;
      };

      # lean4game dev server (Vite on :3000 proxying /api & /stats to :8000) on mist.
      # Rewrite Host to the upstream IP:port so Vite's allowedHosts check accepts it.
      lean4game = {
        host = "192.168.1.189";
        port = 3000;
        proxyExtraConfig = ''
          header_up Host {upstream_hostport}
        '';
      };
    };
  };

  my.beszel.agent = {
    openFirewall = true;
    extraEnvironment = {
      # `/` is the impermanence ephemeral dataset (zroot/root, ~74M used);
      # use /data (zroot/data) as the primary disk metric so the summary bar
      # reflects actual storage usage rather than 0%.
      FILESYSTEM = "/data";
    };
  };

  # AMD Radeon 610M (Raphael) VAAPI transcoding for Jellyfin: amdgpu needs
  # linux-firmware to initialize /dev/dri/renderD128, and graphics.enable
  # provides the Mesa VAAPI drivers.
  hardware.enableRedistributableFirmware = true;
  hardware.graphics.enable = true;

  # only meaningful while jellyfin is enabled (via nixflix.jellyfin below)
  users.users.${config.nixflix.jellyfin.user} = pkgs.lib.mkIf config.nixflix.jellyfin.enable {
    extraGroups = [
      "video"
      "render"
    ];
  };

  # Jellyfin is managed by nixflix.jellyfin below (replacing raw services.jellyfin
  # + services.jellarr).  The 10.11.x pin in ./default.nix is about the Open
  # Subtitles 24.0.0.0 plugin ABI.
  #
  # Pin trap: plugins installed while 12.x ran are still in the data dir and
  # are ABI-incompatible with 10.11.x. TheTVDB_19.0.0.0 threw
  # MissingMethodException in TvdbClientManager's constructor during host
  # startup — fatal, the server never binds. It is parked out of the way in
  # /var/lib/jellyfin/plugins.disabled. Reinstall a 10.11-compatible build, or
  # delete it for good, before dropping this pin.
  my.caddy.services.jellyfin.port = 8096;

  # Contain jellyfin's startup: MemoryHigh throttles the runaway migration run
  # into swap (16G zvol) instead of letting it page through home-assistant and
  # caddy; MemoryMax is the last-resort ceiling. Tune via MEMORY_HIGH once
  # misfit's real RSS headroom is measured.
  #
  # Why it exists: the 12.x startup regression made declarative-jellyfin's init
  # (which booted the server once for DB migrations before touching them) OOM-
  # loop the box at ~27G RSS — https://github.com/Sveske-Juice/declarative-
  # jellyfin/issues/32. Nothing runs that init any more, so this is now belt and
  # braces; keep it until the 12.x behaviour is measured on this box.
  systemd.services.jellyfin.serviceConfig = {
    MemoryHigh = "6G";
    MemoryMax = "8G";
    # die before anything else on this box does
    OOMScoreAdjust = 500;
    # nixpkgs' unit already sets Restart=on-failure
    RestartSec = "30s";
    # jellyfin's unit doesn't set this; .NET would otherwise reserve
    # server-GC heaps per core and overshoot the cgroup cap
    Environment = "DOTNET_gcServer=0";
  };

  # Open Subtitles plugin is now managed declaratively by
  # nixflix.jellyfin.plugins."Open Subtitles" below (which automatically selects
  # the 24.0.0.0 build for Jellyfin 10.11.x and injects OpenSubtitles.com creds).

  # The two Jellyfin library roots, group-writable for the humans only.
  # Without these, `mkdir '/data/Movies/Title (2021)'` fails for yuan and yuanw
  # (both roots were root:root 0755 since the dataset was created), so adding a
  # title to the library needs sudo.
  #
  # `users` and not `data`, deliberately: jellyfin's primary gid *is* `data`
  # (services.jellyfin.group above), so a group-writable library would hand
  # write access on the whole media library to a network-facing web server.
  # `users` (gid 100) has exactly two members, yuan and yuanw, and no service.
  # Setgid so a new title directory inherits the group instead of the creator's
  # primary group. Existing content is left alone — it is yuanw:users 0644 and
  # Jellyfin reads it world-readable, so nothing needs a chgrp -R.
  systemd.tmpfiles.rules = [
    # 2775 + group `media` (users.groups.media below, and the plan's [[#group]]):
    # Radarr/Sonarr create the title directories here, and the setgid bit is what
    # lets a title dir inherit `media` instead of the importer's primary group.
    # The comment that chose `users` over `data` in 2026-10-31 still holds for
    # the part it argued — jellyfin must not be able to write the library — and
    # `media` keeps that property while adding the importers.
    #
    # No chgrp -R of the existing content: the 1746 files stay yuanw:users 0644,
    # which jellyfin reads world-readable as it always has. Where an importer
    # needs to touch one of those titles, chgrp that title's directory, then.
    "d /data/Movies 2775 root media - -"
    "d /data/Shows 2775 root media - -"
    "d /data/Music 2775 root media - -"
    "d /data/Aurral 2775 root media - -"
    "d /data/Books 2775 root media - -"
    "d /data/bookdrop 2775 root media - -"
  ];

  # nixflix — migration Phase 3 (docs/nixflix-migration-plan.org).
  #
  # globals.gids.media is pinned to the live group id: nixflix's default is 169,
  # which would silently orphan every media-group-owned file on activation.
  #
  # The VPN (seeder's Mullvad exit) lives here now: nixflix.vpn builds the
  # namespace (seeder — same name as before, so /run/netns/seeder persists),
  # the wg interface and the kill switch via the vpn-confinement module.  The
  # conf comes from the agenix-backed wg-quick conf (Phase 1), so no key is in
  # the Nix tree.  The addressing (10.240.0.1/.2) is pinned to the old shape:
  # the WebUI serverConfig default binds at namespaceAddress and the vhost
  # below points at it; the default whitelist default (127.0.0.1/32, ::1/128,
  # 192.168.0.0/16) does NOT cover 10.240.0.0/24, so Caddy's connection from the
  # host still requires login (unauthenticated GET /api/v2/app/version → 403).
  # A fourth localhost service would need allowedEgress/allowedIngress added.
  #
  # Categories are empty: the seed tree is one directory, Radarr/Sonarr import
  # via hardlink (never via category saves), and `/data/torrents/default` must
  # never be created — DefaultSavePath is set to /data/torrents itself.
  nixflix = {
    enable = true;
    globals.gids.media = 984;
    # Live UID on misfit (uid=996): nixflix's default 146 would mkForce the UID
    # and orphan /var/lib/jellyfin on activation.
    globals.uids.jellyfin = 996;
    # Pin slskd's UID (matches nixflix's default 253) so impermanence reboots
    # never reassign it and orphan /var/lib/slskd or /data/slskd.
    globals.uids.slskd = 253;
    # Reverse proxy: Caddy, same as before.  enable here so the module itself
    # is in the tree — no nixflix vhosts are generated (see expose below), so
    # the existing my.caddy vhosts keep serving.
    caddy.enable = true;
    caddy.domain = "yuanw.me";

    vpn = {
      enable = true;
      namespace = "seeder";
      wgConfFile = config.clan.core.vars.generators.protonvpn.files.qbit.path;
      # The seeder needs no LAN route.  The default (192.168.1.0/24) would give
      # the namespace a bridge route to the LAN, which the kill switch then
      # drops for new connections — dead config that reads like a promise.
      allowedIngress = [ ];
    };
    torrentClients.qbittorrent = {
      enable = true;
      # Binding, not just the enable: nixflix's defaults (webuiPort 8282,
      # Username admin) would shadow the hand-wired seeder config in the
      # private repo (8080, yuan — see the private arr.nix).
      webuiPort = 8080;
      password = {
        _secret = config.age.secrets.qbittorrent-password.path;
      };
      serverConfig.Preferences.WebUI.Username = "yuan";
      vpn.enable = true;
      # downloadsDir stays at the module's default: it would otherwise duplicate
      # the DefaultSavePath tmpfiles rule (same directory, evaluation dies on
      # the duplicate key).  The module creates one empty 0775 rule for it —
      # harmless, and the live tree is /data/torrents (set below).
      categories = { };
      # The vhost stays hand-wired (TLS, useACMEHost, the *.yuanw.me redirect):
      # the nixflix-generated one would be plain http with no ACME and would
      # collide with the existing vhost for the same name.
      reverseProxy.expose = false;
      serverConfig.BitTorrent.Session.DefaultSavePath = "/data/torrents";
    };

    jellyfin = {
      enable = true;
      # Keep jellyfin's primary group as `data` (not nixflix's default `media`)
      # so Jellyfin never gains write access to /data/Movies or /data/Shows.
      group = "data";
      apiKey = {
        _secret = config.age.secrets.jellyfin-api-key.path;
      };
      # Keep the hand-wired Caddy vhost (my.caddy.services.jellyfin) with ACME TLS.
      reverseProxy.expose = false;
      # Existing admin user on misfit. `mutable = true` leaves the existing user
      # and its password untouched while satisfying nixflix's admin assertion.
      # `password` is only used during initial user creation (never updated for
      # existing users), so "" satisfies nixflix's non-null option type safely.
      users.yuanw = {
        mutable = true;
        password = "";
        policy.isAdministrator = true;
      };
      # AMD Raphael Radeon 610M iGPU at /dev/dri/renderD128.
      # Match VAEntrypointVLD profiles from vainfo — nixflix's default includes
      # mpeg2video and vc1, which the 610M cannot HW-decode (causing ffmpeg to
      # fall back to SW frames and fail in scale_vaapi with exit code 218).
      encoding = {
        hardwareAccelerationType = "vaapi";
        hardwareDecodingCodecs = [
          "h264"
          "hevc"
          "vp9"
          "av1"
        ];
      };
      # Software-only trickplay. The nightly trickplay task on VAAPI took GPU
      # memory from ~29% to ~90% of 16.9 GB within minutes and both hard hangs
      # (2026-12-10 11:23, 2026-12-11 04:00) landed mid trickplay ffmpeg run,
      # with nothing in the kernel log. Playback transcoding stays on VAAPI.
      system.trickplayOptions = {
        enableHwAcceleration = false;
        enableHwEncoding = false;
      };
      plugins."Open Subtitles" = {
        enable = true;
        config = {
          Username = {
            _secret = config.age.secrets.opensubtitles-username.path;
          };
          Password = {
            _secret = config.age.secrets.opensubtitles-password.path;
          };
        };
      };
      # radarr/sonarr set mediaDirs = [] above, so declare the library paths
      # explicitly here. /data/torrents is deliberately not a library.
      libraries = {
        Movies = {
          collectionType = "movies";
          paths = [ "/data/Movies" ];
          enableTrickplayImageExtraction = false;
          extractTrickplayImagesDuringLibraryScan = false;
        };
        Shows = {
          collectionType = "tvshows";
          paths = [ "/data/Shows" ];
          enableTrickplayImageExtraction = false;
          extractTrickplayImagesDuringLibraryScan = false;
        };
        Music = {
          collectionType = "music";
          paths = [ "/data/Music" ];
          enableTrickplayImageExtraction = false;
          extractTrickplayImagesDuringLibraryScan = false;
        };
      };
    };

    # Phase 4 (docs/nixflix-migration-plan.org): host-side Prowlarr + FlareSolverr.
    # flaresolverr binds 127.0.0.1:8191 and auto-registers the FlareSolverr indexer
    # proxy (tag "flaresolverr") in Prowlarr.
    flaresolverr.enable = true;

    prowlarr = {
      enable = true;
      # Keep the hand-wired Caddy vhost (my.caddy.services.prowlarr) with ACME TLS.
      reverseProxy.expose = false;
      settings.server = {
        bindAddress = "127.0.0.1";
        isProxied = true;
      };
      config = {
        apiKey = {
          _secret = config.age.secrets.prowlarr-api-key.path;
        };
        hostConfig = {
          bindAddress = "127.0.0.1";
          authenticationMethod = "forms";
          authenticationRequired = "enabled";
          username = "yuan";
          password = {
            _secret = config.age.secrets.prowlarr-password.path;
          };
        };
        indexers = [
          {
            name = "Nyaa.si";
            prefer_magnet_links = true;
          }
          {
            name = "1337x";
            tags = [ "flaresolverr" ];
          }
          {
            name = "EZTV";
            tags = [ "flaresolverr" ];
          }
          {
            name = "The Pirate Bay";
          }
          {
            name = "NzbPlanet";
            apiKey = {
              _secret = config.age.secrets.nzbplanet-api-key.path;
            };
          }
        ];
      };
    };

    radarr = {
      enable = true;
      # Keep the hand-wired Caddy vhost (my.caddy.services.radarr) with ACME TLS.
      reverseProxy.expose = false;
      # Point at the existing DB directory so no state migration is needed.
      dataDir = "/var/lib/radarr/.config/Radarr";
      # Keep our 2775 root:media setgid tmpfiles rule on /data/Movies instead of
      # nixflix's 0775 rule; rootFolders still declares /data/Movies via the API.
      mediaDirs = [ ];
      settings.server = {
        bindAddress = "127.0.0.1";
        isProxied = true;
      };

      config = {
        apiKey = {
          _secret = config.age.secrets.radarr-api-key.path;
        };
        delayProfiles = [
          {
            enableUsenet = true;
            enableTorrent = true;
            preferredProtocol = "usenet";
            usenetDelay = 0;
            torrentDelay = 0;
            bypassIfHighestQuality = true;
            bypassIfAboveCustomFormatScore = false;
            minimumCustomFormatScore = 0;
            order = 2147483647;
            tags = [ ];
            id = 1;
          }
        ];
        hostConfig = {
          bindAddress = "127.0.0.1";
          authenticationMethod = "forms";
          authenticationRequired = "enabled";
          username = "yuan";
          password = {
            _secret = config.age.secrets.radarr-password.path;
          };
        };
        rootFolders = [ { path = "/data/Movies"; } ];
      };
    };

    sonarr = {
      enable = true;
      # Keep the hand-wired Caddy vhost (my.caddy.services.sonarr) with ACME TLS.
      reverseProxy.expose = false;
      dataDir = "/var/lib/sonarr/.config/NzbDrone";
      mediaDirs = [ ];
      settings.server = {
        bindAddress = "127.0.0.1";
        isProxied = true;
      };
      config = {
        apiKey = {
          _secret = config.age.secrets.sonarr-api-key.path;
        };
        hostConfig = {
          bindAddress = "127.0.0.1";
          authenticationMethod = "forms";
          authenticationRequired = "enabled";
          username = "yuan";
          password = {
            _secret = config.age.secrets.sonarr-password.path;
          };
        };
        rootFolders = [ { path = "/data/Shows"; } ];
      };
    };

    lidarr = {
      enable = true;
      # Keep the hand-wired Caddy vhost (my.caddy.services.lidarr) with ACME TLS.
      reverseProxy.expose = false;
      # Keep our 2775 root:media setgid tmpfiles rule on /data/Music instead of
      # nixflix's 0775 rule; rootFolders still declares /data/Music via the API.
      mediaDirs = [ ];
      settings.server = {
        bindAddress = "127.0.0.1";
        isProxied = true;
      };
      config = {
        apiKey = {
          _secret = config.age.secrets.lidarr-api-key.path;
        };
        delayProfiles = [
          {
            enableUsenet = true;
            enableTorrent = true;
            preferredProtocol = "usenet";
            usenetDelay = 0;
            torrentDelay = 0;
            bypassIfHighestQuality = true;
            bypassIfAboveCustomFormatScore = false;
            minimumCustomFormatScore = 0;
            order = 2147483647;
            tags = [ ];
            id = 1;
          }
        ];
        hostConfig = {
          bindAddress = "127.0.0.1";
          authenticationMethod = "forms";
          authenticationRequired = "enabled";
          username = "yuan";
          password = {
            _secret = config.age.secrets.lidarr-password.path;
          };
        };
        rootFolders = [
          {
            path = "/data/Music";
            defaultQualityProfileId = 1;
            defaultMetadataProfileId = 1;
            defaultMonitorOption = "all";
            defaultNewItemMonitorOption = "all";
            defaultTags = [ ];
            name = "Music";
          }
        ];
      };
    };

    slskd = {
      enable = true;
      # Route Soulseek P2P traffic through its own ProtonVPN namespace (slskvpn)
      # so it gets an independent NAT-PMP forwarded port from qBittorrent.
      vpn = {
        enable = true;
        namespace = "slskvpn";
      };
      # Keep the hand-wired Caddy vhost (my.caddy.services.slskd) with ACME TLS.
      reverseProxy.expose = false;
      # Live on zroot/data alongside /data/torrents and /data/usenet.
      downloadsDir = "/data/slskd";
      username = "yuan";
      password = {
        _secret = config.age.secrets.slskd-password.path;
      };
      apiKey = {
        _secret = config.age.secrets.slskd-api-key.path;
      };
      settings = {
        soulseek = {
          username = {
            _secret = config.age.secrets.slskd-soulseek-username.path;
          };
          password = {
            _secret = config.age.secrets.slskd-soulseek-password.path;
          };
        };
        shares.directories = [
          "/data/Music"
          "/data/Aurral"
        ];
      };
    };

    aurral = {
      enable = true;
      # Keep the hand-wired Caddy vhost (my.caddy.services.aurral) with ACME TLS.
      reverseProxy.expose = false;
      # Separate from Lidarr's /data/Music (Aurral manages/renames/deletes files in libraryDir).
      libraryDir = "/data/Aurral";
      apiKey = {
        _secret = config.clan.core.vars.generators.aurral.files.api-key.path;
      };
      settings.users.yuan = {
        username = "yuan";
        role = "admin";
        password = {
          _secret = config.clan.core.vars.generators.aurral.files.admin-password.path;
        };
      };
      oidc = {
        enable = true;
        issuer = "https://auth.yuanw.me";
        clientId = "aurral";
        clientSecret = {
          _secret = config.clan.core.vars.generators.aurral-oidc.files.client-secret.path;
        };
        redirectUri = "https://aurral.yuanw.me/sso/callback";
        adminUsers = [ "yuan" ];
        domain = "https://auth.yuanw.me";
      };
    };

    usenetClients.sabnzbd = {
      enable = true;
      # Host-side: Usenet uses TLS on port 563 and avoids Mullvad throughput overhead.
      vpn.enable = false;
      # Keep the hand-wired Caddy vhost (my.caddy.services.sabnzbd) with ACME TLS.
      reverseProxy.expose = false;
      # Live on zroot/data so Radarr/Sonarr can hardlink into /data/Movies and /data/Shows.
      downloadsDir = "/data/usenet";
      settings = {
        misc = {
          host = "127.0.0.1";
          port = 8081;
          host_whitelist = "sabnzbd.yuanw.me, 127.0.0.1, localhost";
          api_key = {
            _secret = config.age.secrets.sabnzbd-api-key.path;
          };
          nzb_key = {
            _secret = config.age.secrets.sabnzbd-nzb-key.path;
          };
          username = "yuan";
          password = {
            _secret = config.age.secrets.sabnzbd-password.path;
          };
          permissions = "775";
        };
        servers = [
          {
            name = "newshosting";
            displayname = "Newshosting";
            host = "news.newshosting.com";
            port = 563;
            ssl = true;
            connections = 10;
            username = {
              _secret = config.age.secrets.sabnzbd-newshosting-username.path;
            };
            password = {
              _secret = config.age.secrets.sabnzbd-newshosting-password.path;
            };
          }
        ];
        categories = [
          {
            name = "prowlarr";
            dir = "prowlarr";
            priority = 0;
            pp = 3;
            script = "None";
          }
          {
            name = "radarr";
            dir = "radarr";
            priority = 0;
            pp = 3;
            script = "None";
          }
          {
            name = "sonarr";
            dir = "sonarr";
            priority = 0;
            pp = 3;
            script = "None";
          }
          {
            name = "lidarr";
            dir = "lidarr";
            priority = 0;
            pp = 3;
            script = "None";
          }
          {
            name = "aurral";
            dir = "aurral";
            priority = 0;
            pp = 3;
            script = "None";
          }
        ];
      };
    };

    # TRaSH-Guides custom formats, quality definitions, and profiles (replaces
    # the custom configarr package/unit).  Uses the same 1080p profiles as
    # before (HD Bluray + WEB for Radarr, WEB-1080p for Sonarr) rather than
    # nixflix's default SQP/Alternative profiles; base_url and api_key are
    # wired automatically from nixflix.{radarr,sonarr}.
    recyclarr = {
      enable = true;
      config = {
        radarr.radarr = {
          quality_definition.type = "movie";
          quality_profiles = lib.mkForce [
            {
              trash_id = "d1d67249d3890e49bc12e275d989a7e9"; # HD Bluray + WEB
              reset_unmatched_scores.enabled = true;
            }
          ];
        };
        sonarr.sonarr = {
          quality_definition.type = "series";
          quality_profiles = lib.mkForce [
            {
              trash_id = "72dae194fc92bf828f32cde7744e51a1"; # WEB-1080p
              reset_unmatched_scores.enabled = true;
            }
          ];
        };
      };
    };
  };

  # Prevent radarr/sonarr/lidarr Jellyfin notification registration from racing a
  # jellyfin-plugins restart on plugin updates.
  systemd.services.radarr-notifications.after = [ "jellyfin-plugins.service" ];
  systemd.services.sonarr-notifications.after = [ "jellyfin-plugins.service" ];
  systemd.services.lidarr-notifications.after = [ "jellyfin-plugins.service" ];

  # The seeder lives in the seeder network namespace; the WebUI is reachable
  # from the host at 10.240.0.2:8080 (the namespace address).  Keep the vhost
  # hand-wired: nixflix's auto-generated one (reverseProxy.expose = false
  # above) would serve plain http without ACME.  No basic_auth: the WebUI has
  # its own login (user yuan, password in pass:misfit/qbittorrent/password; its
  # PBKDF2 hash lives in agenix qbittorrent-webui-hash.age and is injected at
  # runtime by the preStart hook in nix-home-private/modules/arr.nix).  Security note: WebUI auth_ip_whitelist defaults to 127.0.0.1/32,
  # ::1/128 and 192.168.0.0/16 — 10.240.0.0/24 is not in that list, so a
  # connection from the host (source 10.240.0.1 via the bridge) is enforced
  # for login: unauthenticated GET /api/v2/app/version must return 403.
  # CSRF: qBittorrent compares Origin/Referer against Host, and Caddy forwards
  # Host unchanged, so a browser at https://qbittorrent.yuanw.me matches.
  # Scripted API calls must send Referer/Origin for http://10.240.0.2:8080/.
  my.caddy.services.qbittorrent = {
    host = "10.240.0.2";
    port = 8080;
  };
  # slskd runs inside its own ProtonVPN namespace (slskvpn, 10.240.1.2:5030).
  # Pin UID 253 (nixflix's `mkForce { ... } // { uid = ... }` puts uid outside mkForce).
  users.users.slskd = lib.mkForce { uid = 253; };
  # Allow slskd-protonvpn-port-forward to update soulseek.listenPort via PATCH /api/v0/options
  # (nixpkgs sets remote_configuration = lib.mkForce false at priority 50).
  services.slskd.settings.remote_configuration = lib.mkOverride 40 true;
  systemd.services.slskd = {
    after = [ "var-lib-slskd.mount" ];
    requires = [ "var-lib-slskd.mount" ];
    unitConfig.RequiresMountsFor = [
      "/data"
      "/var/lib/slskd"
    ];
    serviceConfig.ReadWritePaths = [ "/data/slskd" ];
  };
  my.caddy.services.slskd = {
    host = "10.240.1.2";
    port = 5030;
  };

  # Aurral secrets managed by clan vars (sops-nix).
  clan.core.vars.generators.aurral = {
    files.api-key = { };
    files.admin-password = { };
    runtimeInputs = [
      pkgs.coreutils
      pkgs.openssl
    ];
    script = ''
      openssl rand -hex 16 | tr -d '\n' > "$out/api-key"
      openssl rand -base64 24 | tr -d '/+=\n' | head -c 24 > "$out/admin-password"
    '';
  };
  # Aurral OIDC client secret auto-generated by clan vars and synced into Pocket ID by my.pocket-id.
  clan.core.vars.generators.aurral-oidc = {
    files.client-secret = { };
    runtimeInputs = [
      pkgs.coreutils
      pkgs.openssl
    ];
    script = ''
      openssl rand -hex 24 | tr -d '\n' > "$out/client-secret"
    '';
  };
  # Pin UID 92 (nixflix's `mkForce { ... } // { uid = ... }` puts uid outside mkForce).
  users.users.aurral = lib.mkForce { uid = 92; };
  systemd.services.aurral = {
    after = [
      "var-lib-aurral.mount"
      "nixflix-setup-dirs.service"
    ];
    requires = [
      "var-lib-aurral.mount"
      "nixflix-setup-dirs.service"
    ];
    unitConfig.RequiresMountsFor = [
      "/data"
      "/var/lib/aurral"
    ];
  };
  my.caddy.services.aurral.port = 3001;

  # On-demand CLI to move completed Soulseek downloads into Aurral without
  # touching /data/slskd/complete itself (moving that root directory orphans
  # aurral.service's confinement bind mount) or breaking media-group permissions.
  environment.systemPackages = [
    (
      let
        slskdCompleteDir = "${config.nixflix.slskd.downloadsDir}/complete";
        aurralLibraryDir = config.nixflix.aurral.libraryDir;
        slskdHost = "http://${config.nixflix.slskd.connectionAddress}:${toString config.services.slskd.settings.web.port}";
        slskdApiKeyFile = config.age.secrets.slskd-api-key.path;
      in
      pkgs.writeShellApplication {
        name = "slskd-to-aurral";
        runtimeInputs = [
          pkgs.coreutils
          pkgs.findutils
          pkgs.rsync
          pkgs.curl
          pkgs.gawk
        ];
        text = ''
          SRC_ROOT=${lib.escapeShellArg slskdCompleteDir}
          DST_ROOT=${lib.escapeShellArg aurralLibraryDir}
          SLSKD_HOST=${lib.escapeShellArg slskdHost}
          SLSKD_API_KEY_FILE=${lib.escapeShellArg slskdApiKeyFile}

          usage() {
            cat <<'EOF'
          Usage: slskd-to-aurral [OPTIONS] [ITEM ...]

          Safely move completed Soulseek downloads from /data/slskd/complete into
          /data/Aurral while preserving /data/slskd/complete (and Aurral's bind mount)
          and normalizing ownership/permissions to aurral:media (2770 dirs, 0660 files).

          Options:
            -l, --list           List completed downloads in /data/slskd/complete
            -a, --all            Move all top-level entries in /data/slskd/complete
            -d, --dest SUBDIR    Destination subdirectory under /data/Aurral (e.g. Artist)
            -n, --dry-run        Show what would be moved without changing anything
                --merge          Merge into existing destination dirs without overwriting
                --min-age SECS   Skip items modified within SECS seconds (default: 60)
                --no-rescan      Do not trigger a slskd share rescan after moving
            -h, --help           Show this help

          Examples:
            slskd-to-aurral --list
            slskd-to-aurral -n -d "Bizarre Uproar" "Bizarre Uproar - Hardline (2026) [FLAC] {2026 WEB Remastered, m0ngk}"
            slskd-to-aurral -d "Artist" /data/slskd/complete/"Album Name"
            slskd-to-aurral --all --min-age 120
          EOF
          }

          ORIG_ARGS=("$@")
          LIST_ONLY=0
          MOVE_ALL=0
          DRY_RUN=0
          MERGE=0
          RESCAN=1
          MIN_AGE=60
          DEST_SUBDIR=""
          ITEMS=()

          while (($# > 0)); do
            case "$1" in
              -l|--list)
                LIST_ONLY=1
                shift
                ;;
              -a|--all)
                MOVE_ALL=1
                shift
                ;;
              -d|--dest)
                if (($# < 2)); then
                  echo "Error: $1 requires a subdirectory argument" >&2
                  exit 2
                fi
                DEST_SUBDIR="$2"
                shift 2
                ;;
              -n|--dry-run)
                DRY_RUN=1
                shift
                ;;
              --merge)
                MERGE=1
                shift
                ;;
              --min-age)
                if (($# < 2)) || ! [[ "$2" =~ ^[0-9]+$ ]]; then
                  echo "Error: --min-age requires a non-negative integer" >&2
                  exit 2
                fi
                MIN_AGE="$2"
                shift 2
                ;;
              --no-rescan)
                RESCAN=0
                shift
                ;;
              -h|--help)
                usage
                exit 0
                ;;
              --)
                shift
                while (($# > 0)); do
                  ITEMS+=("$1")
                  shift
                done
                ;;
              -*)
                echo "Error: unknown option: $1" >&2
                usage >&2
                exit 2
                ;;
              *)
                ITEMS+=("$1")
                shift
                ;;
            esac
          done

          if [[ ! -d "$SRC_ROOT" ]]; then
            echo "Error: source directory does not exist: $SRC_ROOT" >&2
            exit 1
          fi
          if [[ ! -d "$DST_ROOT" ]]; then
            echo "Error: destination directory does not exist: $DST_ROOT" >&2
            exit 1
          fi

          SRC_ROOT_REAL=$(realpath -e -- "$SRC_ROOT")
          DST_ROOT_REAL=$(realpath -e -- "$DST_ROOT")

          if ((LIST_ONLY == 1)) || ((MOVE_ALL == 0 && ''${#ITEMS[@]} == 0)); then
            echo "Completed downloads in $SRC_ROOT:"
            shopt -s nullglob
            entries=("$SRC_ROOT_REAL"/*)
            shopt -u nullglob
            if ((''${#entries[@]} == 0)); then
              echo "  (empty)"
            else
              for entry in "''${entries[@]}"; do
                size=$(du -sh -- "$entry" 2>/dev/null | cut -f1)
                mtime=$(stat -c '%y' -- "$entry" | cut -d'.' -f1)
                printf '  %-8s  %s  %s\n' "$size" "$mtime" "$(basename -- "$entry")"
              done
            fi
            exit 0
          fi

          if ((MOVE_ALL == 1 && ''${#ITEMS[@]} > 0)); then
            echo "Error: cannot combine --all with explicit item arguments" >&2
            exit 2
          fi

          if ((DRY_RUN == 0 && EUID != 0)); then
            exec /run/wrappers/bin/sudo -- "$0" "''${ORIG_ARGS[@]}"
          fi

          # Validate destination subdirectory (if given) so it stays strictly inside DST_ROOT.
          DST_PARENT="$DST_ROOT_REAL"
          if [[ -n "$DEST_SUBDIR" ]]; then
            if [[ "$DEST_SUBDIR" == /* ]]; then
              echo "Error: --dest must be a relative path under $DST_ROOT" >&2
              exit 2
            fi
            DST_PARENT=$(realpath -m -- "$DST_ROOT_REAL/$DEST_SUBDIR")
            if [[ "$DST_PARENT" != "$DST_ROOT_REAL"/* ]]; then
              echo "Error: --dest escapes $DST_ROOT: $DEST_SUBDIR" >&2
              exit 2
            fi
          fi

          # Resolve item list.
          RESOLVED_ITEMS=()
          if ((MOVE_ALL == 1)); then
            shopt -s nullglob
            for entry in "$SRC_ROOT_REAL"/*; do
              RESOLVED_ITEMS+=("$entry")
            done
            shopt -u nullglob
            if ((''${#RESOLVED_ITEMS[@]} == 0)); then
              echo "Nothing to move in $SRC_ROOT."
              exit 0
            fi
          else
            for raw in "''${ITEMS[@]}"; do
              if [[ "$raw" == /* ]]; then
                candidate="$raw"
              else
                candidate="$SRC_ROOT_REAL/$raw"
              fi
              if [[ ! -e "$candidate" ]]; then
                echo "Error: not found: $raw" >&2
                exit 1
              fi
              real=$(realpath -e -- "$candidate")
              if [[ "$real" == "$SRC_ROOT_REAL" || "$real" != "$SRC_ROOT_REAL"/* ]]; then
                echo "Error: refusing to move path outside (or equal to) $SRC_ROOT: $raw" >&2
                exit 1
              fi
              RESOLVED_ITEMS+=("$real")
            done
          fi

          DEST_PARENT_READY=0
          ensure_dest_parent() {
            if ((DEST_PARENT_READY == 1)) || [[ "$DST_PARENT" == "$DST_ROOT_REAL" ]]; then
              DEST_PARENT_READY=1
              return 0
            fi
            local rel="''${DST_PARENT#"$DST_ROOT_REAL"/}"
            local cur="$DST_ROOT_REAL"
            local part
            local -a parts=()
            IFS=/ read -r -a parts <<< "$rel"
            for part in "''${parts[@]}"; do
              [[ -n "$part" ]] || continue
              cur="$cur/$part"
              if [[ ! -d "$cur" ]]; then
                if ((DRY_RUN == 1)); then
                  echo "[dry-run] mkdir (2770 aurral:media) $cur"
                else
                  install -d -m 2770 -o aurral -g media -- "$cur"
                fi
              fi
            done
            DEST_PARENT_READY=1
          }

          normalize_perms() {
            local target="$1"
            chown -R aurral:media -- "$target"
            find "$target" -type d -exec chmod 2770 {} +
            find "$target" -type f -exec chmod 0660 {} +
          }

          NOW=$(date +%s)
          MOVED=0
          SKIPPED=0

          for src in "''${RESOLVED_ITEMS[@]}"; do
            name=$(basename -- "$src")
            target="$DST_PARENT/$name"

            if ((MIN_AGE > 0)); then
              newest=$(find "$src" -printf '%T@\n' | awk 'BEGIN{m=0} {v=int($1); if (v>m) m=v} END{print m}')
              age=$((NOW - newest))
              if ((age < MIN_AGE)); then
                echo "Skipping (modified ''${age}s ago, min-age=''${MIN_AGE}s): $name"
                SKIPPED=$((SKIPPED + 1))
                continue
              fi
            fi

            if [[ -e "$target" ]]; then
              if ((MERGE == 0)); then
                echo "Skipping (destination already exists; pass --merge to merge): $target" >&2
                SKIPPED=$((SKIPPED + 1))
                continue
              fi
              if [[ ! -d "$src" || ! -d "$target" ]]; then
                echo "Skipping (--merge only supports directories): $target" >&2
                SKIPPED=$((SKIPPED + 1))
                continue
              fi
              ensure_dest_parent
              if ((DRY_RUN == 1)); then
                echo "[dry-run] merge $src/ -> $target/"
                MOVED=$((MOVED + 1))
                continue
              fi
              echo "Merging: $src -> $target"
              rsync -a --ignore-existing --remove-source-files -- "$src/" "$target/"
              find "$src" -depth -type d -empty -delete
              normalize_perms "$target"
              MOVED=$((MOVED + 1))
            else
              ensure_dest_parent
              if ((DRY_RUN == 1)); then
                echo "[dry-run] move  $src -> $target"
                MOVED=$((MOVED + 1))
                continue
              fi
              echo "Moving: $src -> $target"
              mv -- "$src" "$target"
              normalize_perms "$target"
              MOVED=$((MOVED + 1))
            fi
          done

          echo "Done: moved=$MOVED skipped=$SKIPPED"

          if ((DRY_RUN == 0 && MOVED > 0 && RESCAN == 1)); then
            if [[ -r "$SLSKD_API_KEY_FILE" ]]; then
              api_key=$(tr -d '\r\n' < "$SLSKD_API_KEY_FILE")
              status=$(
                printf 'X-API-Key: %s\n' "$api_key" |
                  curl -s -o /dev/null -w '%{http_code}' -X PUT -H @- "$SLSKD_HOST/api/v0/shares" || true
              )
              if [[ "$status" == "200" || "$status" == "204" ]]; then
                echo "Triggered slskd share rescan (HTTP $status)."
              else
                echo "Warning: slskd share rescan returned HTTP ''${status:-error}." >&2
              fi
            fi
          fi
        '';
      }
    )
  ];

  # ─── Pocket ID (OIDC identity provider at https://auth.yuanw.me) ──────────
  clan.core.vars.generators.pocket-id = {
    files.encryption-key = { };
    runtimeInputs = [
      pkgs.coreutils
      pkgs.openssl
    ];
    script = ''
      openssl rand -base64 32 | tr -d '\n' > "$out/encryption-key"
    '';
  };
  clan.core.vars.generators.pocket-id-api = {
    files.static-api-key = { };
    runtimeInputs = [
      pkgs.coreutils
      pkgs.openssl
    ];
    script = ''
      openssl rand -hex 32 | tr -d '\n' > "$out/static-api-key"
    '';
  };
  users.users.pocket-id.uid = 254;
  users.groups.pocket-id.gid = 254;
  services.pocket-id = {
    enable = true;
    credentials.ENCRYPTION_KEY = config.clan.core.vars.generators.pocket-id.files.encryption-key.path;
    settings = {
      APP_URL = "https://auth.yuanw.me";
      TRUST_PROXY = true;
      ANALYTICS_DISABLED = true;
      HOST = "127.0.0.1";
      PORT = "1411";
    };
  };
  my.pocket-id = {
    enable = true;
    staticApiKeyFile = config.clan.core.vars.generators.pocket-id-api.files.static-api-key.path;
    clients.aurral = {
      name = "Aurral";
      callbackURLs = [ "https://aurral.yuanw.me/sso/callback" ];
      launchURL = "https://aurral.yuanw.me";
      secretFile = config.clan.core.vars.generators.aurral-oidc.files.client-secret.path;
    };
    clients.grimmory = {
      name = "Grimmory";
      callbackURLs = [ "https://grimmory.yuanw.me/oauth2-callback" ];
      launchURL = "https://grimmory.yuanw.me/";
      isPublic = true;
      pkceEnabled = true;
    };
  };
  systemd.services.pocket-id = {
    unitConfig.RequiresMountsFor = [ "/var/lib/pocket-id" ];
    serviceConfig.ExecStartPre = [
      "+${pkgs.coreutils}/bin/install -d -m755 -o pocket-id -g pocket-id /var/lib/pocket-id"
      "+${pkgs.coreutils}/bin/chown -R pocket-id:pocket-id /var/lib/pocket-id"
    ];
  };
  my.caddy.services.auth.port = 1411;

  # ─── Grimmory (ebook/comic/audiobook library at https://grimmory.yuanw.me) ─
  clan.core.vars.generators.grimmory = {
    files.db-password = { };
    runtimeInputs = [
      pkgs.coreutils
      pkgs.openssl
    ];
    script = ''
      openssl rand -base64 24 | tr -d '/+=\n' | head -c 24 > "$out/db-password"
    '';
  };
  users.users.grimmory.uid = 255;
  services.grimmory = {
    enable = true;
    host = "127.0.0.1";
    port = 6060;
    group = "media";
    booksDir = "/data/Books";
    bookdropDir = "/data/bookdrop";
    domain = "grimmory.yuanw.me";
    database.passwordFile = config.clan.core.vars.generators.grimmory.files.db-password.path;
  };
  services.mysql.settings.mysqld.bind-address = "127.0.0.1";
  systemd.services.mysql = {
    after = [ "var-lib-mysql.mount" ];
    requires = [ "var-lib-mysql.mount" ];
    unitConfig.RequiresMountsFor = [ "/var/lib/mysql" ];
    serviceConfig.ExecStartPre = lib.mkBefore [
      "+${pkgs.coreutils}/bin/install -d -m750 -o mysql -g mysql /var/lib/mysql"
    ];
  };
  systemd.services.grimmory =
    let
      oidcProviderJson = builtins.toJSON {
        providerName = "Pocket ID";
        clientId = "grimmory";
        issuerUri = "https://auth.yuanw.me";
        scopes = "openid profile email groups";
        claimMapping = {
          username = "preferred_username";
          name = "name";
          email = "email";
          groups = "groups";
        };
      };
      syncOidcSettings = pkgs.writeShellScript "grimmory-sync-oidc" ''
        set -eu
        mariadb="${lib.getExe' config.services.mysql.package "mariadb"}"
        if [ -n "$("$mariadb" -Nse "SHOW TABLES LIKE 'app_settings';" grimmory)" ]; then
          "$mariadb" grimmory <<'EOF'
        INSERT INTO app_settings (name, val) VALUES
          ('oidc_enabled', 'true'),
          ('oidc_provider_details', '${oidcProviderJson}')
        ON DUPLICATE KEY UPDATE val = VALUES(val);
        EOF
        fi
      '';
    in
    {
      after = [
        "var-lib-grimmory.mount"
        "pocket-id-provision-clients.service"
      ];
      requires = [ "var-lib-grimmory.mount" ];
      unitConfig.RequiresMountsFor = [
        "/data"
        "/var/lib/grimmory"
      ];
      serviceConfig.ExecStartPre = lib.mkMerge [
        (lib.mkBefore [
          "+${pkgs.coreutils}/bin/install -d -m750 -o grimmory -g media /var/lib/grimmory"
        ])
        (lib.mkAfter [
          "+${syncOidcSettings}"
        ])
      ];
    };
  my.caddy.services.grimmory.port = 6060;

  # vpn-confinement does not enable the wireguard kernel module; the tunnel
  # cannot come up without it.  ip_forward comes from vpn-netns.nix.
  boot.kernelModules = [
    "wireguard"
    "netconsole" # see "Hang recovery + post-mortem"
  ];

  # ProtonVPN WireGuard configs (each with NAT-PMP enabled) managed by clan vars.
  # Populate with:
  #   clan vars set misfit protonvpn/qbit < /path/to/qbit.conf
  #   clan vars set misfit protonvpn/slskd < /path/to/slskd.conf
  clan.core.vars.generators.protonvpn = {
    prompts.qbit = {
      description = "ProtonVPN WireGuard config for qBittorrent (with NAT-PMP enabled)";
      type = "multiline";
      persist = true;
    };
    prompts.slskd = {
      description = "ProtonVPN WireGuard config for slskd (with NAT-PMP enabled)";
      type = "multiline";
      persist = true;
    };
  };

  # vpn-confinement's outer WireGuard UDP leaves each namespace via the veth/
  # bridge with the bridge's source IP (10.240.0.0/24 for seeder, 10.240.1.0/24
  # for slskvpn); without this the relay cannot route back and the handshake
  # never completes.
  networking.firewall.extraCommands = ''
    iptables -t nat -A POSTROUTING -s 10.240.0.0/24 -j MASQUERADE
    iptables -t nat -A POSTROUTING -s 10.240.1.0/24 -j MASQUERADE

    # Blast-radius isolation for wg-vps (edge VPS tunnel):
    # Allow ONLY TCP 18080 (the 3-host Caddy ingress listener) and established
    # traffic from wg-vps; drop SSH (22), LAN Caddy (443), and all forwarding
    # from wg-vps into 192.168.1.0/24.
    iptables -I INPUT 1 -i wg-vps -j DROP
    iptables -I INPUT 1 -i wg-vps -p tcp --dport 18080 -j ACCEPT
    iptables -I INPUT 1 -i wg-vps -m conntrack --ctstate ESTABLISHED,RELATED -j ACCEPT
    iptables -I FORWARD 1 -i wg-vps -j DROP
  '';

  networking.firewall.extraStopCommands = ''
    iptables -D INPUT -i wg-vps -m conntrack --ctstate ESTABLISHED,RELATED -j ACCEPT 2>/dev/null || true
    iptables -D INPUT -i wg-vps -p tcp --dport 18080 -j ACCEPT 2>/dev/null || true
    iptables -D INPUT -i wg-vps -j DROP 2>/dev/null || true
    iptables -D FORWARD -i wg-vps -j DROP 2>/dev/null || true
  '';

  # vpnNamespaces addressing pinned to the old shape — the service module does
  # not expose these options, so set them directly.  namespaceAddress is the
  # veth end inside the namespace; bridgeAddress the bridge on the host.  With
  # /24 on the bridge, 10.240.0.2 remains the WebUI address; the default
  # whitelist ranges never cover 10.240.0.0/24.
  vpnNamespaces.seeder = {
    namespaceAddress = "10.240.0.2";
    bridgeAddress = "10.240.0.1";
  };

  # Second ProtonVPN namespace for slskd so it gets its own NAT-PMP forwarded
  # port independent of qBittorrent.  Unique IPv6 addresses avoid colliding with
  # seeder's vpn-confinement defaults (fd93:9701:1d00::1/::2).
  vpnNamespaces.slskvpn = {
    enable = true;
    wireguardConfigFile = config.clan.core.vars.generators.protonvpn.files.slskd.path;
    allowedIngress = [ ];
    namespaceAddress = "10.240.1.2";
    bridgeAddress = "10.240.1.1";
    namespaceAddressIPv6 = "fd93:9701:1d01::2";
    bridgeAddressIPv6 = "fd93:9701:1d01::1";
  };

  # Renew ProtonVPN NAT-PMP forwarded ports every 45s (60s lease) for both
  # qBittorrent (seeder) and slskd (slskvpn), open the leased port in each
  # namespace's INPUT firewall (vpn-confinement sets -P INPUT DROP), and push
  # port changes to each service's HTTP API.
  systemd.services.qbittorrent-protonvpn-port-forward =
    let
      qbCfg = config.nixflix.torrentClients.qbittorrent;
      qbPassFile = config.age.secrets.qbittorrent-password.path;
      ns = qbCfg.vpn.namespace;
      qbHost = "http://${qbCfg.connectionAddress}:${toString config.services.qbittorrent.webuiPort}";
      qbUser = qbCfg.serverConfig.Preferences.WebUI.Username;
    in
    lib.mkIf (config.nixflix.vpn.enable && qbCfg.vpn.enable) {
      description = "ProtonVPN port forwarding for qBittorrent";
      after = [
        "${ns}.service"
        "qbittorrent.service"
      ];
      requires = [
        "${ns}.service"
        "qbittorrent.service"
      ];
      wantedBy = [ "multi-user.target" ];

      path = [
        pkgs.curl
        pkgs.jq
        pkgs.libnatpmp
        pkgs.iproute2
        pkgs.iptables
        pkgs.gawk
      ];

      serviceConfig = {
        Type = "simple";
        Restart = "on-failure";
        RestartSec = "5s";
        RuntimeDirectory = "qbittorrent-protonvpn-port-forward";
        RuntimeDirectoryMode = "0700";
        ExecStart = pkgs.writeShellScript "qbittorrent-protonvpn-port-forward" ''
          QB_HOST="${qbHost}"
          QB_USER="${qbUser}"
          QB_COOKIES="$RUNTIME_DIRECTORY/cookies"

          open_fw_port() {
            local port="$1"
            ip netns exec ${ns} iptables -N protonvpn-pf 2>/dev/null || true
            ip netns exec ${ns} iptables -C INPUT -i ${ns}0 -j protonvpn-pf 2>/dev/null \
              || ip netns exec ${ns} iptables -A INPUT -i ${ns}0 -j protonvpn-pf
            ip netns exec ${ns} iptables -F protonvpn-pf
            ip netns exec ${ns} iptables -A protonvpn-pf -p tcp --dport "$port" -j ACCEPT
            ip netns exec ${ns} iptables -A protonvpn-pf -p udp --dport "$port" -j ACCEPT
          }

          login() {
            printf '%s' "$(cat ${qbPassFile})" | curl -s -c "$QB_COOKIES" \
              -H "Referer: $QB_HOST" \
              --data-urlencode "username=$QB_USER" \
              --data-urlencode "password@-" \
              "$QB_HOST/api/v2/auth/login"
          }

          update_port() {
            local port status
            port="$1"
            open_fw_port "$port"
            login
            status=$(curl -s -o /dev/null -w '%{http_code}' -b "$QB_COOKIES" \
              -H "Referer: $QB_HOST" \
              --data "json={\"listen_port\":$port,\"random_port\":false}" \
              "$QB_HOST/api/v2/app/setPreferences")

            if [ "$status" != "200" ]; then
              echo "Failed to update qBittorrent listen port to $port (HTTP $status)" >&2
              return 1
            fi

            curl -s -b "$QB_COOKIES" \
              -H "Referer: $QB_HOST" \
              --data "hashes=all" \
              "$QB_HOST/api/v2/torrents/reannounce"
          }

          login
          CURRENT_PORT=$(curl -s -b "$QB_COOKIES" \
            -H "Referer: $QB_HOST" \
            "$QB_HOST/api/v2/app/preferences" | jq -r '.listen_port // empty')

          if [ -n "$CURRENT_PORT" ]; then
            open_fw_port "$CURRENT_PORT"
          fi

          while true; do
            UDP_OUT=$(ip netns exec ${ns} natpmpc -a 1 0 udp 60 -g 10.2.0.1)
            ip netns exec ${ns} natpmpc -a 1 0 tcp 60 -g 10.2.0.1 >/dev/null

            PORT=$(echo "$UDP_OUT" | grep "Mapped public port" | awk '{print $4}')

            if [ -z "$PORT" ]; then
              echo "Failed to get port, is the tunnel up?" >&2
              sleep 5
              continue
            fi

            if [ "$PORT" != "$CURRENT_PORT" ]; then
              echo "Port changed: $CURRENT_PORT -> $PORT, updating qBittorrent..."
              if update_port "$PORT"; then
                CURRENT_PORT=$PORT
              fi
            fi

            sleep 45
          done
        '';
      };
    };

  systemd.services.slskd-protonvpn-port-forward =
    let
      slskdCfg = config.nixflix.slskd;
      apiKeyFile = config.age.secrets.slskd-api-key.path;
      ns = slskdCfg.vpn.namespace;
      slskdHost = "http://${slskdCfg.connectionAddress}:${toString config.services.slskd.settings.web.port}";
    in
    lib.mkIf (config.nixflix.vpn.enable && slskdCfg.enable && slskdCfg.vpn.enable) {
      description = "ProtonVPN port forwarding for slskd";
      after = [
        "${ns}.service"
        "slskd.service"
      ];
      requires = [
        "${ns}.service"
        "slskd.service"
      ];
      wantedBy = [ "multi-user.target" ];

      path = [
        pkgs.curl
        pkgs.jq
        pkgs.libnatpmp
        pkgs.iproute2
        pkgs.iptables
        pkgs.gawk
      ];

      serviceConfig = {
        Type = "simple";
        Restart = "on-failure";
        RestartSec = "5s";
        ExecStart = pkgs.writeShellScript "slskd-protonvpn-port-forward" ''
          SLSKD_HOST="${slskdHost}"
          API_KEY=$(cat ${apiKeyFile})

          open_fw_port() {
            local port="$1"
            ip netns exec ${ns} iptables -N protonvpn-pf 2>/dev/null || true
            ip netns exec ${ns} iptables -C INPUT -i ${ns}0 -j protonvpn-pf 2>/dev/null \
              || ip netns exec ${ns} iptables -A INPUT -i ${ns}0 -j protonvpn-pf
            ip netns exec ${ns} iptables -F protonvpn-pf
            ip netns exec ${ns} iptables -A protonvpn-pf -p tcp --dport "$port" -j ACCEPT
            ip netns exec ${ns} iptables -A protonvpn-pf -p udp --dport "$port" -j ACCEPT
          }

          read_current_port() {
            local response status body
            response=$(printf 'X-API-Key: %s\n' "$API_KEY" | curl -s -w '\n%{http_code}' \
              -H @- "$SLSKD_HOST/api/v0/options")
            status=$(echo "$response" | tail -n1)
            body=$(echo "$response" | sed '$d')

            if [ "$status" != "200" ]; then
              echo "Failed to read slskd options (HTTP $status): $body" >&2
              return 1
            fi

            echo "$body" | jq -r '.soulseek.listenPort // empty'
          }

          update_port() {
            local port response status body
            port="$1"
            open_fw_port "$port"
            response=$(printf 'X-API-Key: %s\n' "$API_KEY" | curl -s -w '\n%{http_code}' \
              -H @- -H "Content-Type: application/json" \
              --request PATCH --data "{\"soulseek\":{\"listenPort\":$port}}" \
              "$SLSKD_HOST/api/v0/options")
            status=$(echo "$response" | tail -n1)
            body=$(echo "$response" | sed '$d')

            if [ "$status" != "200" ] && [ "$status" != "204" ]; then
              echo "Failed to update slskd listen port to $port (HTTP $status): $body" >&2
              return 1
            fi

            echo "Updated slskd listen port to $port (HTTP $status)"
          }

          CURRENT_PORT=$(read_current_port || true)
          if [ -n "$CURRENT_PORT" ]; then
            open_fw_port "$CURRENT_PORT"
          fi

          while true; do
            UDP_OUT=$(ip netns exec ${ns} natpmpc -a 1 0 udp 60 -g 10.2.0.1)
            ip netns exec ${ns} natpmpc -a 1 0 tcp 60 -g 10.2.0.1 >/dev/null

            PORT=$(echo "$UDP_OUT" | grep "Mapped public port" | awk '{print $4}')

            if [ -z "$PORT" ]; then
              echo "Failed to get port, is the tunnel up?" >&2
              sleep 5
              continue
            fi

            if [ "$PORT" != "$CURRENT_PORT" ]; then
              echo "Port changed: $CURRENT_PORT -> $PORT, updating slskd..."
              if update_port "$PORT"; then
                CURRENT_PORT=$PORT
              fi
            fi

            sleep 45
          done
        '';
      };
    };

  # Prowlarr — the search layer for the seeder (plan: nix-home-private/docs/
  # misfit-torrent.org, Phase 4). Without it every grab still starts in a
  # browser.
  #
  # Public on purpose, unlike the qBittorrent seeder in the private repo: the
  # Nix here holds no credential. Indexers, their API keys and the qBittorrent
  # download-client entry (http://10.240.0.2:8080 — the daemon lives in the
  # seeder namespace now — user yuan, password in pass:misfit/qbittorrent/password) are
  # UI-only state in Prowlarr's own DB. `settings` is free-form INI and lands
  # world-readable in the store, so anything secret goes through
  # `environmentFiles` as PROWLARR__SECTION__KEY=value lines instead.
  # Prowlarr + FlareSolverr are managed by nixflix above (Phase 4).
  # nixflix.prowlarr uses a static prowlarr:prowlarr user and /var/lib/prowlarr
  # (unlike nixpkgs's DynamicUser + /var/lib/private/prowlarr), so ensure the
  # persistence mount and directory ownership before the daemon starts.
  systemd.services.prowlarr = {
    after = [ "var-lib-prowlarr.mount" ];
    requires = [ "var-lib-prowlarr.mount" ];
    serviceConfig.ExecStartPre = [
      "+${pkgs.coreutils}/bin/install -d -m700 -o prowlarr -g prowlarr /var/lib/prowlarr"
      "+${pkgs.coreutils}/bin/chown -R prowlarr:prowlarr /var/lib/prowlarr"
    ];
  };

  # No basic_auth: Prowlarr has its own forms login, so keep this vhost free of
  # a second prompt.
  my.caddy.services.prowlarr.port = 9696;

  # SABnzbd is managed by nixflix.usenetClients.sabnzbd above (host-side 127.0.0.1:8081).
  # Pin the live UID (uid=982) so impermanence reboots don't reassign it and orphan
  # /data/usenet. Ensure the persistence mount, /data mount, and ownership before
  # sabnzbd-prestart runs.
  users.users.sabnzbd.uid = 982;
  systemd.services.sabnzbd = {
    after = [ "var-lib-sabnzbd.mount" ];
    requires = [ "var-lib-sabnzbd.mount" ];
    unitConfig.RequiresMountsFor = [ "/data" ];
    serviceConfig.ExecStartPre = pkgs.lib.mkBefore [
      "+${pkgs.coreutils}/bin/install -d -m755 -o sabnzbd -g media /var/lib/sabnzbd"
      "+${pkgs.coreutils}/bin/chown -R sabnzbd:media /var/lib/sabnzbd"
    ];
  };
  my.caddy.services.sabnzbd.port = 8081;

  # ─── The arr stack: Radarr, Sonarr, Bazarr, configarr ─────────────────────
  #
  # Plan: nix-home-private/docs/misfit-arr.org — read it before changing any of
  # this. The phases, the acceptance measurements and the reasoning live there;
  # this block carries what cannot be re-derived from it.
  #
  # The shape: Prowlarr searches, qBittorrent grabs into /data/torrents, Radarr
  # and Sonarr hardlink the result into the Jellyfin library and notify it. What
  # is *not* here is what each app keeps in its own DB — the admin account, the
  # qBittorrent download client (http://10.240.0.2:8080, because the daemon has
  # had no host loopback since Phase 5 of the torrent plan), the Prowlarr app
  # entries — same split as services.prowlarr above.

  # One group for everything the importers must write: the seed tree (a hardlink
  # out of it needs READ *and* WRITE on the source file under
  # fs.protected_hardlinks, and Radarr unlinks from it when a download fails) and
  # the two library roots (they mkdir in them).
  #
  # Not `data`: jellyfin's primary gid is `data` (services.jellyfin.group), so a
  # group-writable library would hand a network-facing web server the ability to
  # delete the whole media library. Not `users` either — that is the human group
  # holding yuan and yuanw, and four daemons in it is the same mistake aimed the
  # other way. `jellyfin` joins nothing: it reads everything world-readable, the
  # way it already reads the 1746 files that predate all of this.
  users.groups.media = { };

  # The nixpkgs modules create these users (User=/Group=, not DynamicUser), so
  # declaring membership here merges with their definitions. Deliberately not
  # done for a user no module creates: `users.users.yuanw` is the lesson — an
  # account with isNormalUser/group unset fails the build.
  # Bazarr stays hand-wired (not migrated to nixflix yet); it needs primary
  # group `media` to write .srt files into 2775 root:media title directories.
  # UMask deliberately stays at the module's 0022: Bazarr's files want 0644, which
  # is what lets jellyfin read them without joining anything.
  systemd.services.bazarr.serviceConfig.Group = pkgs.lib.mkForce "media";

  # Radarr and Sonarr are managed by nixflix above (primary group `media` and
  # UMask 0002 natively, auto-wired to qBittorrent, SABnzbd, and Prowlarr).
  # Keep the persistence/data mount guards and directory ownership ExecStartPre.
  systemd.services.radarr = {
    after = [ "var-lib-radarr.mount" ];
    requires = [ "var-lib-radarr.mount" ];
    unitConfig.RequiresMountsFor = [
      "/data"
      "/var/lib/radarr"
    ];
    serviceConfig.ExecStartPre = [
      (
        "+${pkgs.coreutils}/bin/install -d -m700 -o radarr -g media"
        + " /var/lib/radarr /var/lib/radarr/.config /var/lib/radarr/.config/Radarr"
      )
      "+${pkgs.coreutils}/bin/chown -R radarr:media /var/lib/radarr/.config/Radarr"
    ];
  };
  systemd.services.sonarr = {
    after = [ "var-lib-sonarr.mount" ];
    requires = [ "var-lib-sonarr.mount" ];
    unitConfig.RequiresMountsFor = [
      "/data"
      "/var/lib/sonarr"
    ];
    serviceConfig.ExecStartPre = [
      (
        "+${pkgs.coreutils}/bin/install -d -m700 -o sonarr -g media"
        + " /var/lib/sonarr /var/lib/sonarr/.config /var/lib/sonarr/.config/NzbDrone"
      )
      "+${pkgs.coreutils}/bin/chown -R sonarr:media /var/lib/sonarr/.config/NzbDrone"
    ];
  };
  # Pin Lidarr's UID (306, matching nixflix.globals.uids.lidarr) so impermanence
  # reboots never reassign it and orphan /var/lib/lidarr or /data/Music.
  users.users.lidarr.uid = 306;
  systemd.services.lidarr = {
    after = [ "var-lib-lidarr.mount" ];
    requires = [ "var-lib-lidarr.mount" ];
    unitConfig.RequiresMountsFor = [
      "/data"
      "/var/lib/lidarr"
    ];
    serviceConfig.ExecStartPre = [
      "+${pkgs.coreutils}/bin/install -d -m700 -o lidarr -g media /var/lib/lidarr"
      "+${pkgs.coreutils}/bin/chown -R lidarr:media /var/lib/lidarr"
    ];
  };

  my.caddy.services.radarr.port = 7878;
  my.caddy.services.sonarr.port = 8989;
  my.caddy.services.lidarr.port = 8686;
  # No bazarr.yuanw.me, deliberately: Bazarr ships with auth disabled by default,
  # so use `ssh -N -L 6767:127.0.0.1:6767 misfit` when its UI is needed.

  # Subtitles.  The only app of the four whose module has a real secret channel
  # (`_secret` → LoadCredential → a jq pass into DYNACONF_*, bazarr.nix:36-70),
  # so unlike the others it is fully declarative — but the *names* below are its
  # own config.yaml keys and the module declares none of them (freeform type):
  # verified against the file it writes on first start, because an unknown
  # DYNACONF_* name is ignored rather than rejected.
  services.bazarr = {
    enable = true;
    settings = {
      general = {
        port = 6767;
        # Both keys, because the socket is what decides and it disagreed at first:
        # `bind_address` alone left it listening on 0.0.0.0:6767 (measured with
        # ss -ltnp), with `ip: '*'` still in the config it wrote.  `ip` is the one
        # the server binds; `bind_address` is what the rest of the app reads.
        bind_address = "127.0.0.1";
        ip = "127.0.0.1";
      };
      # The nested shape is Bazarr's own: the numbered entries are what it writes
      # back to config.yaml (radarr.radarr1.{ip,port,apikey}) and the unnumbered
      # ones beside them are legacy, left empty on purpose.
      sonarr.sonarr1 = {
        ip = "127.0.0.1";
        port = 8989;
        apikey._secret = config.age.secrets.sonarr-api-key.path;
      };
      radarr.radarr1 = {
        ip = "127.0.0.1";
        port = 7878;
        apikey._secret = config.age.secrets.radarr-api-key.path;
      };
    };
  };

  # TRaSH-Guides sync is now managed by nixflix.recyclarr above (replaces the
  # custom configarr package/unit).

  # Configure keymap in X11
  # services.xserver.xkb.layout = "us";
  # services.xserver.xkb.options = "eurosign:e,caps:escape";

  # Enable CUPS to print documents.
  # services.printing.enable = true;

  # Enable sound.
  # services.pulseaudio.enable = true;
  # OR
  # services.pipewire = {
  #   enable = true;
  #   pulse.enable = true;
  # };

  # Enable touchpad support (enabled default in most desktopManager).
  # services.libinput.enable = true;

  # security.sudo.extraRules = [
  #   {
  #     users = [ "yuanw" ];
  #     commands = [
  #       {
  #         command = "/run/current-system/sw/bin/rsync";
  #         options = [ "NOPASSWD" ];
  #       }
  #     ];
  #   }
  # ];

  users.users.root.openssh.authorizedKeys.keys = [
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIHUg80LmE2cirl2gPfmShkWZh68eIvlD6Uc3swGfcAwY me@yuanwang.ca"
  ];

  users.groups.data = { };
  users.users.yuan = {
    # Account, shared password var, wheel group, and base SSH keys come from
    # Clan's `user-yuan` instance (hosts/clan.nix); host-specific keys, groups,
    # and packages stay here.
    openssh.authorizedKeys.keys = [
      "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIMSvr2qkdnG03/pGLo3aCFTnwmvojKO6m/W74ckC1RPW me@yuanwang.ca"
      # silver's nix daemon logs in as yuan to build x86_64-linux closures here
      # (docs/harmonia-build-hub.org 3.1); the private half is
      # secrets/nix-builder-key.age on silver.
      "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAILeGertBlb+dywvvhHD4vpxH3D7B85q7jkzWSKatVIbJ silver-build-hub"
      # mist's own daemon logs in as yuan as well, to remote-build x86_64-linux drvs
      # it cannot evaluate (hosts/mist.nix nix-builders).  Private half is
      # /etc/nix/misfit-builder-key on mist, deliberately not in the repo.
      "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIJUOVHRIj0Ssus/nrgkatoVcyCi3iPbTNm9E8ElRvi56 mist-nix-builder"
    ];
    extraGroups = [
      "wheel"
      "data"
      "docker"
      # the seed tree + library roots (users.groups.media, and the arr-stack
      # block above): keeps the manual `ln` path working without sudo
      "media"
    ]; # Enable ‘sudo’ for the user.
    packages = with pkgs; [
      tree
      git
      vim
      nix-diff
      lego
      fastfetch
      pciutils
      bluez-experimental
      nmap
      isponsorblocktv
    ];
  };

  environment.shells = [ pkgs.zsh ];

  # Ethernet drivers for stage-1. The wired uplink enp3s0 is an onboard
  # RTL8125B driven by the in-tree r8169 driver (the old "cannot load this
  # firmware" note was wrong: r8169 loads fine — stage-2 runs this driver
  # today and links up even while the optional rtl_nic/rtl8125b-2.fw request
  # fails with -2; that fw file exists nowhere in nixpkgs). Without the
  # module copied+loaded in the initrd, stage-1 has NO NIC at all, so the
  # initrd-ssh unlock shell on port 2222 is unreachable = dead-end boot.
  # igc/i40e (the SFP cards) are idle; harmless, keep them listed.
  boot.initrd.kernelModules = [ "r8169" ]; # modprobed at stage-1 start (modules-load.d)
  boot.initrd.availableKernelModules = [
    "igc"
    "i40e"
    "r8169"
  ]; # copied into the initrd image
  boot.zfs.forceImportRoot = false;
  # Remote-unlock support for the encrypted zroot:
  # - keep asking for the pool passphrase long enough (default 0 = wait
  #   forever; 1800 = finite) that I can answer from an initrd-ssh shell:
  #   ssh -p2222 root@misfit  ->  echo PASSPHRASE | zfs load-key zroot/root
  #   (if the import unit stalls, re-run it from that shell: systemctl restart
  #   zfs-import-zroot.service — the second pass skips datasets already
  #   unlocked and finishes, then rollback + mounts proceed)
  # - without the ordering below, the import unit (DefaultDependencies=no,
  #   after=[modules-load ask-password-console] only) starts racing sshd and
  #   networkd: the prompt can time out while nobody can reach the machine.
  boot.zfs = {
    requestEncryptionCredentials = true;
    passwordTimeout = 1800;
  };

  boot.kernelParams = [
    # DHCP on all NICs in stage-1 (systemd-network-generator). Old value
    # "ip=::::nixos-initrd::dhcp" had an empty DEVICE field = may have
    # configured no interface at all; there is no .network file in the image,
    # so ip= is the only thing that could configure enp3s0.
    "ip=dhcp"
    # cap ZFS ARC at 4 GiB so userspace (jellyfin, hass) has headroom
    "zfs.zfs_arc_max=4294967296"
    # Disable NVMe APST: the Kingston OM8TAP41024K1-A00 (2646:502d) locked up
    # with "Device not ready; aborting reset, CSTS=0x1" under default 100 ms
    # latency tolerance (which lets it enter PS3/PS4 deep sleep).
    "nvme_core.default_ps_max_latency_us=0"
  ];

  # ─── Hang recovery + post-mortem ───────────────────────────────────
  # The two hangs above left the box wedged (fans flat out) until a power
  # cycle and wrote nothing to the journal: tasks piled up in D state while
  # the disk-backed journal could no longer flush. Turn any such hang into a
  # panic, reboot by itself, and leave the oops somewhere that survives.
  boot.kernel.sysctl = {
    "kernel.panic" = 10; # reboot 10 s after a panic
    "kernel.panic_on_oops" = 1;
    "kernel.softlockup_panic" = 1;
    "kernel.hardlockup_panic" = 1;
    # The hangs presented as blocked tasks, not spinning CPUs; this is the
    # detector that catches that. 240 s rather than the 120 s default so a
    # slow ZFS txg sync under scrub can't trip it.
    "kernel.hung_task_timeout_secs" = 240;
    "kernel.hung_task_panic" = 1;
  };
  # SP5100 TCO hardware watchdog (/dev/watchdog0): if PID 1 itself stops
  # being scheduled the board resets after 30 s.
  systemd.settings.Manager.RuntimeWatchdogSec = "30s";

  # Panic dmesg goes to EFI pstore (efi_pstore is already the backend);
  # systemd-pstore moves it here on the next boot. Persisted below, since /
  # is rolled back every boot.
  # Live kernel messages also go to silver over netconsole, so a hang that
  # never panics still leaves a trail: `journalctl -t netconsole-misfit` on
  # silver. Configured through configfs once enp3s0 is up, rather than as a
  # module option at boot, so the target's MAC can be resolved first.
  systemd.services.netconsole = {
    description = "Send kernel messages to silver over netconsole";
    wantedBy = [ "multi-user.target" ];
    wants = [ "network-online.target" ];
    after = [
      "network-online.target"
      "sys-kernel-config.mount"
    ];
    path = [
      pkgs.iproute2
      pkgs.iputils
      pkgs.gawk
    ];
    serviceConfig = {
      Type = "oneshot";
      RemainAfterExit = true;
    };
    script = ''
      set -eu
      target=/sys/kernel/config/netconsole/silver
      [ -d "$target" ] || mkdir "$target"
      [ "$(cat "$target/enabled")" = 1 ] && echo 0 > "$target/enabled"
      ping -c1 -W2 192.168.1.216 >/dev/null || true
      mac=$(ip neigh show 192.168.1.216 dev enp3s0 | awk '{ for (i = 1; i < NF; i++) if ($i == "lladdr") { print $(i + 1); exit } }')
      echo enp3s0 > "$target/dev_name"
      echo 192.168.1.190 > "$target/local_ip"
      echo 192.168.1.216 > "$target/remote_ip"
      echo 6666 > "$target/remote_port"
      echo "''${mac:-ff:ff:ff:ff:ff:ff}" > "$target/remote_mac"
      echo 1 > "$target/enabled"
    '';
    preStop = "echo 0 > /sys/kernel/config/netconsole/silver/enabled || true";
  };

  # give network + sshd a chance to come up before the pool-unlock prompt
  # waits on a human; keep the module's own deps + add sshd/networkd (safe
  # whatever the list-merge semantics; duplicates are harmless)
  boot.initrd.systemd.services.zfs-import-zroot = {
    wants = [
      "sshd.service"
      "systemd-networkd.service"
    ];
    after = [
      "systemd-modules-load.service"
      "systemd-ask-password-console.service"
      "sshd.service"
      "systemd-networkd.service"
      "systemd-networkd-wait-online.service"
    ];
    serviceConfig = {
      Type = "oneshot";
      RemainAfterExit = true;
      TimeoutStartSec = 3600;
    };
  };
  # systemd stage 1 replaces postDeviceCommands; roll back the ephemeral
  # root dataset to @blank after the pool is imported, before sysroot mounts
  boot.initrd.systemd.services.zfs-rollback = {
    description = "Roll back the root ZFS dataset to @blank";
    wantedBy = [ "initrd.target" ];
    requires = [ "zfs-import-zroot.service" ];
    after = [ "zfs-import-zroot.service" ];
    before = [ "sysroot.mount" ];
    unitConfig.DefaultDependencies = "no";
    serviceConfig.Type = "oneshot";
    path = [ config.boot.zfs.package ];
    script = ''
      zfs rollback -r zroot/root@blank
    '';
  };

  fileSystems."/persist".neededForBoot = true;
  fileSystems."/persistSave".neededForBoot = true;
  fileSystems."/sshkeys".neededForBoot = true;

  # /persistSave is neededForBoot = true, whereas the /var/lib/sops-nix bind mount
  # only comes up later under systemd — after initrd-nixos-activation runs sops-install-secrets.
  sops.age.keyFile = lib.mkForce "/persistSave/var/lib/sops-nix/key.txt";

  environment.persistence."/persist" = {
    hideMounts = true;
    directories = [
      "/home"
      "/var/log"
      "/var/lib/nixos"
      "/var/lib/systemd/pstore"
      "/var/lib/private"
      "/etc/nixos"
    ];
    files = [
      "/etc/machine-id"
    ];
  };

  environment.persistence."/persistSave" = {
    hideMounts = true;
    directories = [
      "/var/lib/acme"
      "/var/lib/caddy"
      "/var/lib/tailscale"
      "/var/lib/hass"
      "/var/lib/jellyfin"
      "/var/lib/isponsorblocktv"
      "/var/lib/prowlarr"
      "/var/lib/sabnzbd"
      "/var/lib/radarr"
      "/var/lib/sonarr"
      "/var/lib/lidarr"
      "/var/lib/slskd"
      "/var/lib/aurral"
      "/var/lib/pocket-id"
      "/var/lib/grimmory"
      "/var/lib/mysql"
      "/var/lib/bazarr"
      "/etc/secrets"
      "/var/lib/sops-nix"
    ];
  };

  # ─── ZFS snapshots (sanoid) ─────────────────────────────────────────
  # Retention for the two persistence datasets and the media library.
  # Deliberately *not* managed here:
  #   zroot/root   — ephemeral, rolled back to @blank every boot, so a
  #                  sanoid snapshot of it is always stale by definition.
  #                  (@blank stays ours: sanoid only ever prunes snapshots
  #                  named autosnap_*, so a foreign name is invisible to it
  #                  — checked against the sanoid 2.3.0 source.)
  #   zroot/root/nix  — the store is rebuildable, snapshots buy nothing
  #   zroot/root/swap — zvol, nothing to roll back to
  services.sanoid = {
    # hourly snap+prune pass (module default interval = "hourly")
    enable = true;

    templates.default = {
      autosnap = true;
      autoprune = true;
      hourly = 24;
      daily = 14;
      monthly = 6;
    };

    # Media library: mostly static, so hourlies add metadata with no
    # recovery value. 30 daily + 12 monthly covers "someone deleted an
    # episode" without eating the pool.
    templates.media = {
      autosnap = true;
      autoprune = true;
      hourly = 0;
      daily = 30;
      monthly = 12;
    };

    datasets = {
      "zroot/root/persist".useTemplate = [ "default" ];
      "zroot/root/persistSave".useTemplate = [ "default" ];
      # PHI gets its own dataset (services.healthsave-observatory.dataset) so
      # it can be snapshotted, cloned or zfs-sent without the rest of /persistSave
      "zroot/root/persistSave/healthsave".useTemplate = [ "default" ];
      "zroot/data".useTemplate = [ "media" ];
    };
  };

  services.openssh.hostKeys = [
    {
      path = "/sshkeys/ssh_host_ed25519_key";
      type = "ed25519";
    }
    {
      path = "/sshkeys/ssh_host_rsa_key";
      type = "rsa";
      bits = 4096;
    }
  ];

  boot.initrd.network = {
    enable = true;
    ssh = {
      enable = true;
      port = 2222;
      # Throwaway initrd-only host key (NEVER reuse /sshkeys production host
      # keys — they would sit on the unencrypted boot disk; nixpkgs warns).
      # An absolute *string* makes initrd-secrets copy it from misfit's own
      # filesystem at activation, so no build host needs the file in its tree.
      # A path literal (`../../secrets/...`) only ever worked when the builder
      # had that untracked file rsynced in: a git-based flake source drops
      # .gitignore'd files, so the initrd shipped an sshd with no host key and
      # remote boot was dead on arrival (and `colmena apply` fails at
      # install-bootloader with "failed to create initrd secrets!").
      hostKeys = [ "/etc/secrets/initrd/ssh_host_ed25519_key" ];
      authorizedKeys = [
        "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIMSvr2qkdnG03/pGLo3aCFTnwmvojKO6m/W74ckC1RPW me@yuanwang.ca"
        "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIHUg80LmE2cirl2gPfmShkWZh68eIvlD6Uc3swGfcAwY me@yuanwang.ca"
      ];

    };
  };
  # programs.firefox.enable = true;

  # List packages installed in system profile.
  # You can use https://search.nixos.org/ to find more packages (and options).
  # environment.systemPackages = with pkgs; [
  #   vim # Do not forget to add an editor to edit configuration.nix! The Nano editor is also installed by default.
  #   wget
  # ];

  # Some programs need SUID wrappers, can be configured further or are
  # started in user sessions.
  # programs.mtr.enable = true;
  # programs.gnupg.agent = {
  #   enable = true;
  #   enableSSHSupport = true;
  # };

  # List services that you want to enable:

  # Enable the OpenSSH daemon.
  # services.openssh.enable = true;

  # Open ports in the firewall.
  # networking.firewall.allowedTCPPorts = [ ... ];
  # networking.firewall.allowedUDPPorts = [ ... ];
  # Or disable the firewall altogether.
  # networking.firewall.enable = false;

  # Copy the NixOS configuration file and link it from the resulting system
  # (/run/current-system/configuration.nix). This is useful in case you
  # accidentally delete configuration.nix.
  # does not work with flake
  # system.copySystemConfiguration = true;

  hardware.bluetooth = {
    enable = true;
    powerOnBoot = true;
    settings = {
      General = {
        Experimental = true; # Show battery charge of Bluetooth devices
      };
    };
  };
  nix = {
    # package = pkgs.nixVersions.git;
    gc = {
      automatic = true;
      dates = "weekly";
      options = "--delete-older-than 10d";
    };
    optimise = {
      automatic = true;
      dates = [ "weekly" ];
    };
    settings.allowed-users = [
      "root"
      "yuan"
    ];
  };

  # This option defines the first version of NixOS you have installed on this particular machine,
  # and is used to maintain compatibility with application data (e.g. databases) created on older NixOS versions.
  #
  # Most users should NEVER change this value after the initial install, for any reason,
  # even if you've upgraded your system to a new NixOS release.
  #
  # This value does NOT affect the Nixpkgs version your packages and OS are pulled from,
  # so changing it will NOT upgrade your system - see https://nixos.org/manual/nixos/stable/#sec-upgrading for how
  # to actually do that.
  #
  # This value being lower than the current NixOS release does NOT mean your system is
  # out of date, out of support, or vulnerable.
  #
  # Do NOT change this value unless you have manually inspected all the changes it would make to your configuration,
  # and migrated your data accordingly.
  #
  # For more information, see `man configuration.nix` or https://nixos.org/manual/nixos/stable/options#opt-system.stateVersion .
  #
  # The Phase 5.8 IPsec lab peer lived here -- strongswan-swanctl with a lab.conf
  # pointing at 10.1.0.1, an esp accept rule, 500/4500/5201, and a unit putting
  # 10.90.0.2/32 on enp4s0. Removed 2026-10-17 with the cutover, as that block
  # always said to do; the gateway's half was already gone and the kernel patches
  # in hosts/mono-gateway/default.nix are unrelated to this tunnel, so keep them.

  system.stateVersion = "25.05"; # Did you read the comment?
}
