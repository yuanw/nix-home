{
  config,
  lib,
  modulesPath,
  pkgs,
  ...
}:
let
  # Keep true during initial `clan machines install edge` bootstrap.
  # Once `edge` has joined Tailscale, been signed with `tailscale lock sign`,
  # and `ssh yuan@edge` over tailscale0 works, flip to false (and do the same
  # in infra/edge.nix) so SSH is Tailscale-only.
  bootstrapSsh = false;

  misfitWgPubPath = ../../vars/per-machine/misfit/wg-misfit/public-key/value;
  misfitWgPub =
    if builtins.pathExists misfitWgPubPath then
      lib.strings.trim (builtins.readFile misfitWgPubPath)
    else
      null;

  # Cloudflare edge IP ranges for real client IP restoration on proxied
  # (orange-cloud) vhosts ONLY. Never include on grey-cloud vhosts (jellyfin),
  # where an attacker could spoof CF-Connecting-IP directly.
  cfRealIpConfig = ''
    set_real_ip_from 173.245.48.0/20;
    set_real_ip_from 103.21.244.0/22;
    set_real_ip_from 103.22.200.0/22;
    set_real_ip_from 103.31.4.0/22;
    set_real_ip_from 141.101.64.0/18;
    set_real_ip_from 108.162.192.0/18;
    set_real_ip_from 190.93.240.0/20;
    set_real_ip_from 188.114.96.0/20;
    set_real_ip_from 197.234.240.0/22;
    set_real_ip_from 198.41.128.0/17;
    set_real_ip_from 162.158.0.0/15;
    set_real_ip_from 104.16.0.0/13;
    set_real_ip_from 104.24.0.0/14;
    set_real_ip_from 172.64.0.0/13;
    set_real_ip_from 131.0.72.0/22;
    set_real_ip_from 2400:cb00::/32;
    set_real_ip_from 2606:4700::/32;
    set_real_ip_from 2803:f800::/32;
    set_real_ip_from 2405:b500::/32;
    set_real_ip_from 2405:8100::/32;
    set_real_ip_from 2a06:98c0::/29;
    set_real_ip_from 2c0f:f248::/32;
    real_ip_header CF-Connecting-IP;
  '';

  misfitIngress = "http://10.200.0.2:18080";
in
{
  imports = [
    (modulesPath + "/profiles/qemu-guest.nix")
  ];

  # ─── Hardware / Boot (DigitalOcean x86_64 KVM, Legacy BIOS) ───────────
  boot.loader.grub = {
    enable = true;
    efiSupport = false;
  };
  # Compressed RAM swap gives comfortable headroom on a 1 GiB droplet.
  zramSwap.enable = true;
  boot.initrd.availableKernelModules = [
    "virtio_pci"
    "virtio_scsi"
    "virtio_blk"
    "virtio_net"
    "sd_mod"
    "xhci_pci"
  ];

  networking.hostName = "edge";
  # DigitalOcean droplets assign public IPv4/IPv6 via Cloud-Init ConfigDrive
  # (not plain DHCPv4); cloud-init writes systemd-networkd units from it.
  networking.useNetworkd = true;
  networking.useDHCP = false;
  services.cloud-init = {
    enable = true;
    network.enable = true;
  };
  time.timeZone = "UTC";
  i18n.defaultLocale = "en_US.UTF-8";

  nix.settings = {
    experimental-features = [
      "nix-command"
      "flakes"
    ];
    auto-optimise-store = true;
    trusted-users = [
      "root"
      "yuan"
    ];
  };
  nix.gc = {
    automatic = true;
    dates = "weekly";
    options = "--delete-older-than 14d";
  };

  # ─── Admin User & SSH ─────────────────────────────────────────────────
  security.sudo.wheelNeedsPassword = false;
  users.users.yuan = {
    isNormalUser = true;
    extraGroups = [ "wheel" ];
    openssh.authorizedKeys = {
      keys = [
        "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIHUg80LmE2cirl2gPfmShkWZh68eIvlD6Uc3swGfcAwY me@yuanwang.ca"
        "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIFpYgmWwtRG7vlRbtWheYrtHl9E9qx84sdU+YlE8w+CZ me@yuanwang.ca"
      ];
      keyFiles = [ ../../keys/id_mldsa87_p384.pub ];
    };
  };

  services.openssh = {
    enable = true;
    package = pkgs.openssh_10_7;
    openFirewall = false;
    hostKeys = [
      {
        path = "/etc/ssh/ssh_host_ed25519_key";
        type = "ed25519";
      }
      {
        path = "/etc/ssh/ssh_host_mldsa87_p384_key";
        type = "mldsa87-p384";
      }
    ];
    settings = {
      PermitRootLogin = "no";
      PasswordAuthentication = false;
      KbdInteractiveAuthentication = false;
      HostKeyAlgorithms = "^ssh-mldsa87-p384";
      PubkeyAcceptedAlgorithms = "^ssh-mldsa87-p384";
    };
  };

  # ─── Tailscale (Admin SSH Plane) ──────────────────────────────────────
  services.tailscale = {
    enable = true;
    openFirewall = true;
    extraSetFlags = [ "--accept-dns=false" ];
  };

  # ─── WireGuard Ingress Tunnel (edge 10.200.0.1 <-> misfit 10.200.0.2) ─
  clan.core.vars.generators.wg-edge = {
    files.private-key = { };
    files.public-key.secret = false;
    runtimeInputs = [ pkgs.wireguard-tools ];
    script = ''
      wg genkey | tee "$out/private-key" | wg pubkey > "$out/public-key"
    '';
  };

  networking.wireguard.interfaces.wg-vps = {
    ips = [ "10.200.0.1/30" ];
    listenPort = 51820;
    privateKeyFile = config.clan.core.vars.generators.wg-edge.files.private-key.path;
    peers = lib.optionals (misfitWgPub != null) [
      {
        publicKey = misfitWgPub;
        allowedIPs = [ "10.200.0.2/32" ];
      }
    ];
  };

  # ─── Firewall (nftables) ──────────────────────────────────────────────
  networking.nftables.enable = true;
  networking.firewall = {
    enable = true;
    trustedInterfaces = [ "tailscale0" ];
    interfaces."wg-vps".allowedTCPPorts = [ 45876 ];
    allowedTCPPorts = [
      80
      443
    ]
    ++ lib.optionals bootstrapSsh [ 22 ];
    allowedUDPPorts = [ 51820 ];
  };

  # ─── Beszel Agent (pull-only over wg-vps, zero secrets on edge) ───────
  # Authenticated with silver's Beszel hub SSH public key; reachable only over
  # wg-vps (10.200.0.1:45876) via misfit's LAN proxy (192.168.1.190:45877).
  services.beszel.agent = {
    enable = true;
    openFirewall = false;
    environment = {
      LISTEN = "10.200.0.1:45876";
      KEY = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIMMGwpXriL/W7Wq602pWSdU0KdxjBGZbpipV/n++vdvC";
    };
  };
  systemd.services.beszel-agent = {
    after = [ "wireguard-wg-vps.service" ];
    wants = [ "wireguard-wg-vps.service" ];
  };

  # ─── ACME + Nginx Reverse Proxy (Explicit 3-Host Allowlist) ───────────
  security.acme = {
    acceptTerms = true;
    defaults.email = "me@yuanwang.ca";
  };

  services.nginx = {
    enable = true;
    recommendedProxySettings = true;
    recommendedTlsSettings = true;
    recommendedOptimisation = true;
    recommendedGzipSettings = true;

    appendHttpConfig = ''
      limit_req_zone $binary_remote_addr zone=auth_limit:10m rate=10r/m;
      limit_req_zone $binary_remote_addr zone=web_limit:10m rate=30r/s;
      limit_conn_zone $binary_remote_addr zone=stream_conn:10m;
      limit_req_status 429;
      limit_conn_status 429;
    '';

    virtualHosts = {
      # Drop direct-IP scans and forged Host headers (e.g. cockpit.yuanw.me).
      "_" = {
        default = true;
        rejectSSL = true;
        locations."/".return = "444";
      };

      # Grey-cloud (direct DNS): media streaming, no Cloudflare proxy.
      "jellyfin.yuanw.me" = {
        enableACME = true;
        forceSSL = true;
        locations = {
          "/" = {
            proxyPass = misfitIngress;
            proxyWebsockets = true;
            extraConfig = ''
              limit_req zone=web_limit burst=60 nodelay;
              proxy_buffering off;
              client_max_body_size 20M;
            '';
          };
          "= /Users/AuthenticateByName" = {
            proxyPass = misfitIngress;
            extraConfig = ''
              limit_req zone=auth_limit burst=5 nodelay;
            '';
          };
          "= /Users/AuthenticateWithQuickConnect" = {
            proxyPass = misfitIngress;
            extraConfig = ''
              limit_req zone=auth_limit burst=5 nodelay;
            '';
          };
          "~ ^/(Videos|Audio|Items)/" = {
            proxyPass = misfitIngress;
            extraConfig = ''
              limit_conn stream_conn 20;
              proxy_buffering off;
              proxy_read_timeout 3600s;
            '';
          };
        };
      };

      # Orange-cloud (Cloudflare Proxy): Aurral music UI (OIDC via Pocket ID).
      "aurral.yuanw.me" = {
        enableACME = true;
        forceSSL = true;
        extraConfig = cfRealIpConfig;
        locations = {
          "/" = {
            proxyPass = misfitIngress;
            proxyWebsockets = true;
            extraConfig = ''
              limit_req zone=web_limit burst=60 nodelay;
            '';
          };
          "/sso/" = {
            proxyPass = misfitIngress;
            extraConfig = ''
              limit_req zone=auth_limit burst=5 nodelay;
            '';
          };
          "/api/auth/" = {
            proxyPass = misfitIngress;
            extraConfig = ''
              limit_req zone=auth_limit burst=5 nodelay;
            '';
          };
        };
      };

      # Orange-cloud (Cloudflare Proxy): Pocket ID (passkey-only OIDC for Aurral).
      "auth.yuanw.me" = {
        enableACME = true;
        forceSSL = true;
        extraConfig = cfRealIpConfig;
        locations = {
          "/" = {
            proxyPass = misfitIngress;
            extraConfig = ''
              limit_req zone=web_limit burst=40 nodelay;
            '';
          };
          "/api/webauthn/" = {
            proxyPass = misfitIngress;
            extraConfig = ''
              limit_req zone=auth_limit burst=5 nodelay;
            '';
          };
          "/api/one-time-access-token/" = {
            proxyPass = misfitIngress;
            extraConfig = ''
              limit_req zone=auth_limit burst=5 nodelay;
            '';
          };
        };
      };
    };
  };

  # ─── CrowdSec IDS + nftables Bouncer ──────────────────────────────────
  services.crowdsec = {
    enable = true;
    extraGroups = [ "nginx" ];
    hub.collections = [
      "crowdsecurity/nginx"
      "crowdsecurity/http-cve"
    ];
    settings.acquisitions = [
      {
        filenames = [
          "/var/log/nginx/access.log"
          "/var/log/nginx/error.log"
        ];
        labels.type = "nginx";
      }
    ];
  };

  services.crowdsec-firewall-bouncer = {
    enable = true;
    registerBouncer.enable = true;
    createRulesets = true;
  };

  environment.systemPackages = with pkgs; [
    curl
    htop
    tmux
    vim
    wireguard-tools
  ];

  system.stateVersion = "25.11";
}
