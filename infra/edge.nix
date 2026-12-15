{ lib, ... }:
let
  # Keep true during initial `clan machines install edge` bootstrap.
  # Once `edge` has joined Tailscale, been signed with `tailscale lock sign`,
  # and SSH over `tailscale0` is verified, flip to false and run `just infra-apply`.
  bootstrapSsh = false;
in
{
  provider = {
    # Reads HCLOUD_TOKEN from environment (injected by infra/justfile from pass).
    hcloud = { };
    # Reads CLOUDFLARE_API_TOKEN from environment (injected by infra/justfile from pass).
    cloudflare = { };
  };

  data.cloudflare_zone.yuanw_me = {
    filter.name = "yuanw.me";
  };

  resource.hcloud_ssh_key.yuan = {
    name = "yuan-primary";
    public_key = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIHUg80LmE2cirl2gPfmShkWZh68eIvlD6Uc3swGfcAwY me@yuanwang.ca";
  };

  resource.hcloud_firewall.edge = {
    name = "edge-ingress";
    rule = [
      {
        description = "HTTP (ACME HTTP-01 + HTTPS redirect)";
        direction = "in";
        protocol = "tcp";
        port = "80";
        source_ips = [
          "0.0.0.0/0"
          "::/0"
        ];
      }
      {
        description = "HTTPS ingress";
        direction = "in";
        protocol = "tcp";
        port = "443";
        source_ips = [
          "0.0.0.0/0"
          "::/0"
        ];
      }
      {
        description = "WireGuard tunnel from misfit";
        direction = "in";
        protocol = "udp";
        port = "51820";
        source_ips = [
          "0.0.0.0/0"
          "::/0"
        ];
      }
      {
        description = "Tailscale direct P2P";
        direction = "in";
        protocol = "udp";
        port = "41641";
        source_ips = [
          "0.0.0.0/0"
          "::/0"
        ];
      }
    ]
    ++ lib.optionals bootstrapSsh [
      {
        description = "Temporary SSH for nixos-anywhere bootstrap";
        direction = "in";
        protocol = "tcp";
        port = "22";
        source_ips = [
          "0.0.0.0/0"
          "::/0"
        ];
      }
    ];
  };

  resource.hcloud_server.edge = {
    name = "edge";
    server_type = "cpx11"; # x86_64 AMD, 2 vCPU, 2 GB RAM, 40 GB SSD (US hil supports x86_64; cax11 ARM64 is EU-only)
    location = "hil"; # Hillsboro, OR
    # Base image overwritten by `clan machines install edge` (nixos-anywhere).
    image = "debian-12";
    ssh_keys = [ "\${hcloud_ssh_key.yuan.id}" ];
    firewall_ids = [ "\${hcloud_firewall.edge.id}" ];
    public_net = {
      ipv4_enabled = true;
      ipv6_enabled = true;
    };
  };

  # Explicit public DNS allowlist only — never create a public *.yuanw.me wildcard.
  resource.cloudflare_dns_record = {
    auth = {
      zone_id = "\${data.cloudflare_zone.yuanw_me.zone_id}";
      name = "auth.yuanw.me";
      type = "A";
      content = "\${hcloud_server.edge.ipv4_address}";
      ttl = 1; # Auto (required when proxied = true)
      proxied = true;
    };

    aurral = {
      zone_id = "\${data.cloudflare_zone.yuanw_me.zone_id}";
      name = "aurral.yuanw.me";
      type = "A";
      content = "\${hcloud_server.edge.ipv4_address}";
      ttl = 1;
      proxied = true;
    };

    # Grey-cloud (DNS-only): streaming video through Cloudflare free proxy violates ToS.
    jellyfin = {
      zone_id = "\${data.cloudflare_zone.yuanw_me.zone_id}";
      name = "jellyfin.yuanw.me";
      type = "A";
      content = "\${hcloud_server.edge.ipv4_address}";
      ttl = 300;
      proxied = false;
    };

    # Grey-cloud endpoint for misfit's outbound WireGuard tunnel (avoids hardcoding VPS IP).
    wg_edge = {
      zone_id = "\${data.cloudflare_zone.yuanw_me.zone_id}";
      name = "wg.edge.yuanw.me";
      type = "A";
      content = "\${hcloud_server.edge.ipv4_address}";
      ttl = 300;
      proxied = false;
    };
  };

  output = {
    edge_ipv4 = {
      value = "\${hcloud_server.edge.ipv4_address}";
      description = "Public IPv4 of the Hetzner edge VPS";
    };
    edge_ipv6 = {
      value = "\${hcloud_server.edge.ipv6_address}";
      description = "Public IPv6 of the Hetzner edge VPS";
    };
  };
}
