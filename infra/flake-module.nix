{ inputs, ... }:
{
  perSystem =
    { pkgs, system, ... }:
    let
      terranixConfig = inputs.terranix.lib.terranixConfiguration {
        inherit system;
        modules = [
          ./backend.nix
          ./edge-do.nix
        ];
      };
    in
    {
      packages.terranix-config = terranixConfig;
      packages.opentofu = pkgs.opentofu;

      checks.terranix-eval =
        pkgs.runCommand "terranix-eval"
          {
            nativeBuildInputs = [ pkgs.jq ];
          }
          ''
            jq -e '.resource.hcloud_server == null' ${terranixConfig} > /dev/null
            jq -e '.resource.digitalocean_droplet.edge_do.region == "tor1"' ${terranixConfig} > /dev/null
            jq -e '.resource.digitalocean_droplet.edge_do.size == "s-1vcpu-1gb"' ${terranixConfig} > /dev/null
            jq -e '.resource.cloudflare_dns_record.jellyfin.proxied == false' ${terranixConfig} > /dev/null
            jq -e '.resource.cloudflare_dns_record.aurral.proxied == true' ${terranixConfig} > /dev/null
            jq -e '.resource.cloudflare_dns_record.auth.proxied == true' ${terranixConfig} > /dev/null
            touch $out
          '';
    };
}
