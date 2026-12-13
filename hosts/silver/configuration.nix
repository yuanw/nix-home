{
  pkgs,
  config,
  lib,
  ...
}:

{
  imports = [ ./hardware-configuration.nix ];

  # ─── Bootloader ─────────────────────────────────────────────────────
  boot.loader.systemd-boot.enable = true;
  boot.loader.efi.canTouchEfiVariables = true;
  boot.loader.systemd-boot.configurationLimit = 10;

  # ─── Networking ─────────────────────────────────────────────────────
  networking.hostName = "silver";
  # Wired: the box lives on the USB-Ethernet dongle, so NetworkManager only ever
  # manages the cable. No Wi-Fi, so no agenix secret and no declarative profile.
  networking.networkmanager.enable = true;

  # ─── Time zone / locale ─────────────────────────────────────────────
  time.timeZone = "America/Regina";
  i18n.defaultLocale = "en_US.UTF-8";

  # ─── User ───────────────────────────────────────────────────────────
  users.users.yuanw = {
    isNormalUser = true;
    extraGroups = [
      "wheel"
      "video"
    ];
    openssh.authorizedKeys.keys = [
      "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIHUg80LmE2cirl2gPfmShkWZh68eIvlD6Uc3swGfcAwY me@yuanwang.ca"
      "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIFpYgmWwtRG7vlRbtWheYrtHl9E9qx84sdU+YlE8w+CZ me@yuanwang.ca"
    ];
  };

  # Managed by Clan's `user-yuan` instance (hosts/clan.nix) for account,
  # shared password var, wheel group, and SSH keys; add host-specific groups here.
  users.users.yuan.extraGroups = [ "video" ];
  security.sudo.wheelNeedsPassword = false;

  # ─── SSH ────────────────────────────────────────────────────────────
  services.openssh = {
    enable = true;
    settings = {
      PermitRootLogin = "no";
      PasswordAuthentication = false;
    };
  };

  # ─── mDNS (Avahi) ───────────────────────────────────────────────────
  services.avahi = {
    enable = true;
    nssmdns4 = true;
    publish = {
      enable = true;
      addresses = true;
      workstation = true;
    };
  };

  # ─── Telemetry │ Cockpit + PCP ──────────────────────────────────────
  # Caddy is deliberately NOT imported here yet: modules/caddy.nix serves
  # yuanw.me and local misfit services, and *.yuanw.me is routed to misfit by
  # the e8450. Moving that role here is a separate cutover. See
  # docs/nixos-macbook-pro-plan.org Step 6.
  services.cockpit-local = {
    enable = true;
    openFirewall = true;
  };
  services.pcp = {
    enable = true;
    preset = "standalone";
    openFirewall = true;
    allowedNetworks = [
      "127.0.0.0/8"
      "::1/128"
      "192.168.0.0/16"
      "10.0.0.0/8"
    ];
  };

  # ─── Homepage dashboard ─────────────────────────────────────────────
  # Local silver services (Cockpit, Harmonia) register themselves via
  # `my.homepage.services`; remote LAN services are listed here.
  # Exposed on :8082 for LAN access and proxied as https://homepage.yuanw.me
  # by misfit's Caddy.
  age.secrets.homepage-secrets.file = ../../secrets/homepage-secrets.age;

  my.homepage =
    let
      mkBeszelWidgets =
        systemId: rows:
        map (fields: {
          type = "beszel";
          url = "http://127.0.0.1:8090";
          username = "{{HOMEPAGE_VAR_BESZEL_USER}}";
          password = "{{HOMEPAGE_VAR_BESZEL_PASS}}";
          inherit systemId fields;
          version = 2;
        }) rows;
    in
    {
      enable = true;
      openFirewall = true;
      environmentFile = config.age.secrets.homepage-secrets.path;
      services = {
        Silver = {
          icon = "nixos.png";
          href = "https://beszel.yuanw.me/system/silver";
          description = "Telemetry & Nix cache hub";
          widgets = mkBeszelWidgets "xqydyjkkwhk32o1" [
            [
              "cpu"
              "memory"
              "disk"
              "temp"
            ]
            [
              "load"
              "network"
              "battery"
              "uptime"
            ]
          ];
        };
        Misfit = {
          icon = "nixos.png";
          href = "https://beszel.yuanw.me/system/misfit";
          description = "Home server & media";
          widgets = mkBeszelWidgets "xrs0e9t4s4wcf9i" [
            [
              "cpu"
              "memory"
              "disk"
              "temp"
            ]
            [
              "load"
              "network"
              "services"
              "uptime"
            ]
          ];
        };
        "Mono Gateway" = {
          icon = "router.png";
          href = "https://beszel.yuanw.me/system/mono-gateway";
          description = "LAN router & AdGuard Home";
          widgets = mkBeszelWidgets "7veya0qtnvg1ayx" [
            [
              "cpu"
              "memory"
              "disk"
              "network"
            ]
            [
              "load"
              "temp"
              "services"
              "uptime"
            ]
          ];
        };
        "DGX Spark" = {
          icon = "nvidia.png";
          href = "https://beszel.yuanw.me/system/spark";
          description = "AI workstation (GB10)";
          widgets = mkBeszelWidgets "6ob6okxrwnao2ss" [
            [
              "cpu"
              "memory"
              "gpu"
              "temp"
            ]
            [
              "disk"
              "load"
              "network"
              "uptime"
            ]
          ];
        };
        Jellyfin = {
          icon = "jellyfin.png";
          href = "https://jellyfin.yuanw.me";
          description = "Media server";
          siteMonitor = "https://jellyfin.yuanw.me";
        };
        Sonarr = {
          icon = "sonarr.png";
          href = "https://sonarr.yuanw.me";
          description = "TV shows";
          siteMonitor = "https://sonarr.yuanw.me";
        };
        Radarr = {
          icon = "radarr.png";
          href = "https://radarr.yuanw.me";
          description = "Movies";
          siteMonitor = "https://radarr.yuanw.me";
        };
        Lidarr = {
          icon = "lidarr.png";
          href = "https://lidarr.yuanw.me";
          description = "Music";
          siteMonitor = "https://lidarr.yuanw.me";
        };
        Prowlarr = {
          icon = "prowlarr.png";
          href = "https://prowlarr.yuanw.me";
          description = "Indexers";
          siteMonitor = "https://prowlarr.yuanw.me";
        };
        qBittorrent = {
          icon = "qbittorrent.png";
          href = "https://qbittorrent.yuanw.me";
          description = "Torrent client";
          siteMonitor = "https://qbittorrent.yuanw.me";
        };
        SABnzbd = {
          icon = "sabnzbd.png";
          href = "https://sabnzbd.yuanw.me";
          description = "Usenet client";
          siteMonitor = "https://sabnzbd.yuanw.me";
        };
        slskd = {
          icon = "slskd.png";
          href = "https://slskd.yuanw.me";
          description = "Soulseek client";
          siteMonitor = "https://slskd.yuanw.me";
        };
        Aurral = {
          icon = "mdi-music-circle";
          href = "https://aurral.yuanw.me";
          description = "Music discovery & streaming";
          siteMonitor = "https://aurral.yuanw.me";
        };
        "Pocket ID" = {
          icon = "pocket-id.png";
          href = "https://auth.yuanw.me";
          description = "OIDC identity provider";
          siteMonitor = "https://auth.yuanw.me/healthz";
        };
        "Home Assistant" = {
          icon = "home-assistant.png";
          href = "https://ha.yuanw.me";
          description = "Home automation";
          siteMonitor = "https://ha.yuanw.me";
        };
        HealthSave = {
          icon = "mdi-heart-pulse";
          href = "https://healthsave.yuanw.me/health";
          description = "HealthSave Observatory API";
          siteMonitor = "https://healthsave.yuanw.me/health";
        };
        "DGX Spark Cockpit" = {
          icon = "cockpit.png";
          href = "https://cockpit.yuanw.me";
          description = "Server management (dgx-spark)";
          ping = "http://dgx-spark.lan:9090";
        };
        TensorFold = {
          icon = "mdi-brain";
          href = "https://tensorfold.yuanw.me";
          description = "Local LLM inference (dgx-spark)";
          ping = "http://dgx-spark.lan:8888";
        };
        "AdGuard Home" = {
          icon = "adguard-home.png";
          href = "https://agh.yuanw.me";
          description = "LAN DNS & ad blocking";
          ping = "http://192.168.1.1:3000";
        };
        OpenWrt = {
          icon = "openwrt.png";
          href = "https://openwrt.yuanw.me";
          description = "Access point (e8450)";
          ping = "http://192.168.1.2";
        };
        Grafana = {
          icon = "grafana.png";
          href = "https://monitoring.yuanw.me/grafana/";
          description = "Clan metrics & logs (Mimir + Loki)";
          siteMonitor = "https://monitoring.yuanw.me/grafana/api/health";
        };
      };
    };

  # ─── Uptime Kuma ────────────────────────────────────────────────────
  # Local silver services (Cockpit, Harmonia, Homepage, Uptime Kuma) register
  # their own monitors via `my.uptime-kuma.monitors`; remote LAN services are
  # declared here. Exposed on :3001 and proxied as https://uptime-kuma.yuanw.me
  # by misfit's Caddy.
  age.secrets.uptime-kuma-credentials.file = ../../secrets/uptime-kuma-credentials.age;

  my.uptime-kuma = {
    enable = true;
    openFirewall = true;
    credentialsFile = config.age.secrets.uptime-kuma-credentials.path;
    monitors = {
      jellyfin.url = "https://jellyfin.yuanw.me";
      sonarr.url = "https://sonarr.yuanw.me";
      radarr.url = "https://radarr.yuanw.me";
      lidarr.url = "https://lidarr.yuanw.me";
      prowlarr.url = "https://prowlarr.yuanw.me";
      qbittorrent.url = "https://qbittorrent.yuanw.me";
      sabnzbd.url = "https://sabnzbd.yuanw.me";
      slskd.url = "https://slskd.yuanw.me";
      aurral.url = "https://aurral.yuanw.me";
      pocket-id.url = "https://auth.yuanw.me/healthz";
      home-assistant.url = "https://ha.yuanw.me";
      healthsave.url = "https://healthsave.yuanw.me/health";
      dgx-spark-cockpit = {
        type = "port";
        host = "dgx-spark.lan";
        port = 9090;
      };
      tensorfold = {
        type = "port";
        host = "dgx-spark.lan";
        port = 8888;
      };
      adguard-home = {
        host = "192.168.1.1";
        port = 3000;
      };
      openwrt.url = "http://192.168.1.2";
      grafana.url = "https://monitoring.yuanw.me/grafana/api/health";
    };
  };

  # ─── Beszel ─────────────────────────────────────────────────────────
  # Hub runs on :8090 (proxied as https://beszel.yuanw.me by misfit's Caddy)
  # and auto-registers with Homepage and Uptime Kuma. Local agent stays
  # behind the firewall (hub polls it via 127.0.0.1:45876).
  my.beszel = {
    hub = {
      enable = true;
      openFirewall = true;
    };
    agent.enable = true;
  };

  # ─── Scrutiny ───────────────────────────────────────────────────────
  # Hub runs on :8080 (proxied as https://scrutiny.yuanw.me by misfit's Caddy,
  # and reachable over LAN at http://silver.lan:8080 for remote collectors) and
  # auto-registers with Homepage and Uptime Kuma.
  my.scrutiny = {
    hub = {
      enable = true;
      openFirewall = true;
    };
    collector.enable = true;
  };

  # ─── netconsole sink for misfit ─────────────────────────────────────
  # misfit streams kernel messages here (see "Hang recovery + post-mortem" in
  # hosts/misfit/configuration.nix) so a hard hang that never reaches its own
  # disk still leaves a trail: `journalctl -t netconsole-misfit`.
  systemd.services.netconsole-misfit = {
    description = "Receive misfit kernel messages over netconsole";
    wantedBy = [ "multi-user.target" ];
    after = [ "network.target" ];
    serviceConfig = {
      ExecStart = "${pkgs.socat}/bin/socat -u UDP4-RECV:6666,range=192.168.1.190/32 STDOUT";
      StandardOutput = "journal";
      SyslogIdentifier = "netconsole-misfit";
      DynamicUser = true;
      Restart = "always";
    };
  };
  # Only misfit may send; nothing else on the LAN reaches the port.
  networking.firewall.extraCommands = ''
    iptables -A nixos-fw -p udp -s 192.168.1.190 --dport 6666 -j nixos-fw-accept
  '';

  # ─── Clan monitoring (Mimir + Loki + Grafana) ───────────────────────
  # Server role is assigned in hosts/clan.nix with proxy.enable = false so
  # Grafana advertises https://monitoring.yuanw.me/grafana/ (TLS terminates on
  # misfit's Caddy, which proxies monitoring.yuanw.me -> silver.lan:80).
  # Mimir defaults to :3001, which collides with Uptime Kuma above.
  services.mimir.configuration.server.http_listen_port = lib.mkForce 3003;

  networking.firewall.allowedTCPPorts = [ 80 ];

  services.nginx = {
    enable = true;
    clientMaxBodySize = "16m";
    preStart = ''
      ln -sfn "$CREDENTIALS_DIRECTORY" /run/nginx/credentials
    '';
    virtualHosts."monitoring.yuanw.me" = {
      default = true;
      locations = {
        "/mimir/" = {
          basicAuthFile = "/run/nginx/credentials/mimir-auth-htpasswd";
          proxyPass = "http://127.0.0.1:${toString config.services.mimir.configuration.server.http_listen_port}${config.services.mimir.configuration.server.http_path_prefix}/";
        };
        "/loki/" = {
          basicAuthFile = "/run/nginx/credentials/loki-auth-htpasswd";
          proxyPass = "http://127.0.0.1:${toString config.services.loki.configuration.server.http_listen_port}${config.services.loki.configuration.server.http_path_prefix}/";
        };
        "/grafana/" = {
          proxyPass = "http://127.0.0.1:${toString config.services.grafana.settings.server.http_port}/";
          proxyWebsockets = true;
        };
      };
    };
  };

  systemd.services.nginx.serviceConfig.LoadCredential = [
    "mimir-auth-htpasswd:${config.clan.core.vars.generators.mimir-auth.files.htpasswd.path}"
    "loki-auth-htpasswd:${config.clan.core.vars.generators.loki-auth.files.htpasswd.path}"
  ];

  # ─── Swap ───────────────────────────────────────────────────────────
  zramSwap.enable = true;

  # ─── Nix ────────────────────────────────────────────────────────────
  nixpkgs.config.allowUnfree = true;
  nix.settings.trusted-users = [
    "root"
    "yuanw"
  ];
  # No nix.gc here: services.harmonia-cache brings services.harmonia.gc, which
  # replaces it with the same 30d retention plus an ensureFree floor.  Running
  # both is a declared nixpkgs warning.

  # ─── Binary cache │ Harmonia ────────────────────────────────────────
  # Serves this host's /nix/store to the LAN on :5000, signed with the silver-1
  # key (secrets/harmonia-sign-key.age).  LAN only: harmonia has no auth and no
  # TLS.  Plan: docs/harmonia-build-hub.org Phase 1.
  services.harmonia-cache.enable = true;

  # ─── Build hub │ the three LAN builders ─────────────────────────────
  # silver schedules, mist/misfit/dgx-spark compile (Phase 3).  Variant A: the
  # Mac evaluates (it has the private flake input), copies the .drv closure
  # here, and `nix-store --realise --max-jobs 0` dispatches each drv to the
  # builder matching its system and copies the outputs back for Harmonia to
  # sign.  No local compile is suppressed by a global max-jobs = 0: that would
  # make `just remote-apply silver`, which builds on the target, depend on
  # misfit being up.  The trigger passes --max-jobs 0 instead.
  #
  # publicHostKey is the base64 of the whole `ssh-ed25519 AAAA…` line, not the
  # bare blob — nix base64-decodes it into a single-key known_hosts file and
  # passes -oUserKnownHostsFile (verified against nix 2.34.9's ssh.cc, and by
  # connecting with and without a wrong key).  It is what stops a stale DHCP
  # lease from becoming a builder, so it is not optional.
  age.secrets.nix-builder-key.file = ../../secrets/nix-builder-key.age;

  nix = {
    distributedBuilds = true;

    # Let the builders substitute their own inputs.  The plan had this off so
    # "silver sends the inputs"; with it off, a builder may not use *any*
    # substituter, so the aarch64-linux CUDA paths that dgx-spark normally
    # fetches from cache.nixos-cuda.org / graham33 / ai.cachix were compiled
    # from source instead — 20 nvcc + 20 ptxas, load 38, an hour in, on the box
    # holding an 86 G inference model.  Substituted inputs still arrive in
    # silver's store, because the outputs that depend on them are copied back.
    settings.builders-use-substitutes = true;

    buildMachines = [
      {
        hostName = "mist.lan";
        system = "aarch64-darwin";
        protocol = "ssh-ng";
        sshUser = "yuan";
        sshKey = config.age.secrets.nix-builder-key.path;
        # mist is also the control box and sleeps; it is opportunistic, so it
        # gets a speedFactor that loses every tie against misfit.
        maxJobs = 6;
        speedFactor = 2;
        # nixpkgs tags kernel, LLVM, CUDA and similar drvs with requiredFeatures
        # = [ "big-parallel" ], and a machine only takes those if it lists the
        # feature.  With no supportedFeatures anywhere, `nix-store --realise
        # --max-jobs 0` fails them outright ("Failed to find a machine for remote
        # build", hit on linux-7.0.14-nvidia).  All three boxes have the cores for
        # it; the Spark's own build parallelism is capped on the builder side.
        supportedFeatures = [ "big-parallel" ];
        publicHostKey = "c3NoLWVkMjU1MTkgQUFBQUMzTnphQzFsWkRJMU5URTVBQUFBSUxscWxjZ1pXMDVEN0F1TmZiMWR5eUgwWHJDZElXR0JRWWd3L0tNamNVZFA=";
      }
      {
        hostName = "misfit.lan";
        system = "x86_64-linux";
        protocol = "ssh-ng";
        sshUser = "yuan";
        sshKey = config.age.secrets.nix-builder-key.path;
        maxJobs = 8;
        speedFactor = 4;
        supportedFeatures = [ "big-parallel" ];
        publicHostKey = "c3NoLWVkMjU1MTkgQUFBQUMzTnphQzFsWkRJMU5URTVBQUFBSUR4K0RhMEdLNVBQM2hza1luTG4xemQvMmlQbkxNS2wwUzZRMm8rZi9ERVE=";
      }
      {
        hostName = "dgx-spark.lan";
        system = "aarch64-linux";
        protocol = "ssh-ng";
        sshUser = "yuanw";
        sshKey = config.age.secrets.nix-builder-key.path;
        # Inference box: 20 cores, 81G already resident in a model.  One job.
        maxJobs = 1;
        supportedFeatures = [ "big-parallel" ];
        speedFactor = 1;
        publicHostKey = "c3NoLWVkMjU1MTkgQUFBQUMzTnphQzFsWkRJMU5URTVBQUFBSUJsZjhpVi9VK0lPMjJQR2M2eVpNYmZ3WkI3V3BrN0w3bkQ5QVpBcHdRQlM=";
      }
    ];
  };

  # `nix-store --realise --add-root /nix/var/nix/gcroots/cache/$t --indirect`
  # creates the symlink client-side, so the trigger's user has to be able to
  # write the directory: yuanw is in wheel (verified: without this the first
  # realise died with "creating directory … Permission denied").  Inside
  # /nix/var/nix/gcroots, so the standard gcroots scan and Harmonia's GC both
  # see the roots without services.harmonia.gc.gcRootsDirs.
  systemd.tmpfiles.rules = [
    "d /nix/var/nix/gcroots/cache 0775 root wheel - -"
  ];

  # ─── Mac hardware tweaks (profile covers the rest) ──────────────────
  # 11-5 is the dual-GPU 15" profile and, unlike 11-4, does not set this.
  hardware.graphics.enable = true;
  # No camera on a telemetry box, and its firmware is extracted from macOS.
  hardware.facetimehd.enable = false;

  # Headless: logind suspends on lid close by default. The ExternalPower variant
  # defaults to "user" (= follows this one) and Docked defaults to "ignore", so
  # this covers the closed-lid case on its own. shortcut: still suspends if
  # someone flips those back; add them if the box ever runs docked with the lid
  # closed.
  services.logind.settings.Login.HandleLidSwitch = "ignore";

  # ─── System packages ────────────────────────────────────────────────
  environment.systemPackages = with pkgs; [
    curl
    git
    htop
    tmux
    tree
    vim
    wget
    pciutils
    smartmontools
  ];

  system.stateVersion = "25.05";
}
