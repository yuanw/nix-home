{ ... }:
{
  terraform = {
    required_providers = {
      digitalocean = {
        source = "digitalocean/digitalocean";
        version = "~> 2.40";
      };
      cloudflare = {
        source = "cloudflare/cloudflare";
        version = "~> 5.0";
      };
    };

    # Remote state in Cloudflare R2 (S3-compatible).
    # Endpoint URL is injected at `tofu init` via -backend-config in infra/justfile
    # using `pass infra/r2-account-id`, so the account ID stays out of git.
    backend.s3 = {
      bucket = "yuanw-tofu-state";
      key = "edge/terraform.tfstate";
      region = "auto";
      skip_credentials_validation = true;
      skip_metadata_api_check = true;
      skip_region_validation = true;
      skip_requesting_account_id = true;
      skip_s3_checksum = true;
      use_path_style = true;
    };
  };
}
