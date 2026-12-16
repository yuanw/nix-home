{ lib, ... }:
let
  # Keep true during initial `clan machines install edge` bootstrap on DO.
  # Flip to false once Tailscale + Tailnet Lock SSH is verified.
  bootstrapSsh = true;
in
{
  provider = {
    # Reads DIGITALOCEAN_TOKEN from environment (injected by infra/justfile from pass).
    digitalocean = { };
    # Reads CLOUDFLARE_API_TOKEN from environment (injected by infra/justfile from pass).
    cloudflare = { };
  };

  data.cloudflare_zone.yuanw_me = {
    filter.name = "yuanw.me";
  };

  resource.digitalocean_ssh_key.yuan = {
    name = "yuan-primary";
    public_key = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIHUg80LmE2cirl2gPfmShkWZh68eIvlD6Uc3swGfcAwY me@yuanwang.ca";
  };

  resource.digitalocean_droplet.edge_do = {
    name = "edge-do";
    # Temporarily 2 GiB RAM for nixos-anywhere kexec (444 MiB initrd needs >1 GiB).
    # resize_disk = false keeps the 25 GiB disk so we can shrink right back to
    # s-1vcpu-1gb ($6/mo) after `clan machines install edge` finishes.
    size = "s-1vcpu-2gb";
    resize_disk = false;
    region = "tor1"; # Toronto, Canada
    # Base image overwritten by nixos-anywhere / `clan machines install edge`.
    # Use Debian (not Ubuntu 24.04, which enables CONFIG_KEXEC_SIG_FORCE and blocks kexec).
    image = "debian-13-x64";
    ipv6 = true;
    ssh_keys = [ "\${digitalocean_ssh_key.yuan.fingerprint}" ];
  };

  resource.digitalocean_firewall.edge_do = {
    name = "edge-do-ingress";
    droplet_ids = [ "\${digitalocean_droplet.edge_do.id}" ];

    inbound_rule = [
      {
        protocol = "tcp";
        port_range = "80";
        source_addresses = [
          "0.0.0.0/0"
          "::/0"
        ];
      }
      {
        protocol = "tcp";
        port_range = "443";
        source_addresses = [
          "0.0.0.0/0"
          "::/0"
        ];
      }
      {
        protocol = "udp";
        port_range = "51820";
        source_addresses = [
          "0.0.0.0/0"
          "::/0"
        ];
      }
      {
        protocol = "udp";
        port_range = "41641";
        source_addresses = [
          "0.0.0.0/0"
          "::/0"
        ];
      }
    ]
    ++ lib.optionals bootstrapSsh [
      {
        protocol = "tcp";
        port_range = "22";
        source_addresses = [
          "0.0.0.0/0"
          "::/0"
        ];
      }
    ];

    # DigitalOcean firewalls drop outbound traffic unless explicitly allowed.
    outbound_rule = [
      {
        protocol = "tcp";
        port_range = "1-65535";
        destination_addresses = [
          "0.0.0.0/0"
          "::/0"
        ];
      }
      {
        protocol = "udp";
        port_range = "1-65535";
        destination_addresses = [
          "0.0.0.0/0"
          "::/0"
        ];
      }
      {
        protocol = "icmp";
        destination_addresses = [
          "0.0.0.0/0"
          "::/0"
        ];
      }
    ];
  };

  # Explicit public DNS allowlist only — never create a public *.yuanw.me wildcard.
  resource.cloudflare_dns_record = {
    auth = {
      zone_id = "\${data.cloudflare_zone.yuanw_me.zone_id}";
      name = "auth.yuanw.me";
      type = "A";
      content = "\${digitalocean_droplet.edge_do.ipv4_address}";
      ttl = 1; # Auto (required when proxied = true)
      proxied = true;
    };

    aurral = {
      zone_id = "\${data.cloudflare_zone.yuanw_me.zone_id}";
      name = "aurral.yuanw.me";
      type = "A";
      content = "\${digitalocean_droplet.edge_do.ipv4_address}";
      ttl = 1;
      proxied = true;
    };

    # Grey-cloud (DNS-only): streaming video through Cloudflare free proxy violates ToS.
    jellyfin = {
      zone_id = "\${data.cloudflare_zone.yuanw_me.zone_id}";
      name = "jellyfin.yuanw.me";
      type = "A";
      content = "\${digitalocean_droplet.edge_do.ipv4_address}";
      ttl = 300;
      proxied = false;
    };

    # Grey-cloud endpoint for misfit's outbound WireGuard tunnel.
    wg_edge = {
      zone_id = "\${data.cloudflare_zone.yuanw_me.zone_id}";
      name = "wg.edge.yuanw.me";
      type = "A";
      content = "\${digitalocean_droplet.edge_do.ipv4_address}";
      ttl = 300;
      proxied = false;
    };
  };

  output = {
    edge_do_ipv4 = {
      value = "\${digitalocean_droplet.edge_do.ipv4_address}";
      description = "Public IPv4 of the DigitalOcean edge-do droplet";
    };
    edge_do_ipv6 = {
      value = "\${digitalocean_droplet.edge_do.ipv6_address}";
      description = "Public IPv6 of the DigitalOcean edge-do droplet";
    };
  };
}
