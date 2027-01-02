{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.my.pocket-id;

  clientSubmodule = lib.types.submodule (
    { name, ... }:
    {
      options = {
        name = lib.mkOption {
          type = lib.types.str;
          default = name;
          description = "Display name of the OIDC client in Pocket ID.";
        };

        description = lib.mkOption {
          type = lib.types.str;
          default = "";
          description = "Optional description of the OIDC client.";
        };

        callbackURLs = lib.mkOption {
          type = lib.types.listOf lib.types.str;
          default = [ ];
          description = "Allowed OIDC redirect/callback URLs.";
        };

        logoutCallbackURLs = lib.mkOption {
          type = lib.types.listOf lib.types.str;
          default = [ ];
          description = "Allowed OIDC post-logout redirect URLs.";
        };

        launchURL = lib.mkOption {
          type = lib.types.nullOr lib.types.str;
          default = null;
          description = "Optional application launch URL shown in Pocket ID.";
        };

        isPublic = lib.mkOption {
          type = lib.types.bool;
          default = false;
          description = "Whether this is a public client (no client secret).";
        };

        pkceEnabled = lib.mkOption {
          type = lib.types.bool;
          default = true;
          description = "Whether PKCE is enabled for this client.";
        };

        skipConsent = lib.mkOption {
          type = lib.types.bool;
          default = false;
          description = "Whether to skip the consent prompt for this client.";
        };

        requiresReauthentication = lib.mkOption {
          type = lib.types.bool;
          default = false;
          description = "Whether users must re-authenticate when signing into this client.";
        };

        secretFile = lib.mkOption {
          type = lib.types.nullOr lib.types.path;
          default = null;
          description = "Path to a file containing the client secret (at least 16 printable ASCII chars) to sync into Pocket ID.";
        };
      };
    }
  );

  clientsJson = pkgs.writeText "pocket-id-clients.json" (
    builtins.toJSON (
      lib.mapAttrs (id: client: {
        inherit id;
        inherit (client)
          name
          description
          callbackURLs
          logoutCallbackURLs
          launchURL
          isPublic
          pkceEnabled
          skipConsent
          requiresReauthentication
          ;
        secretFile = if client.secretFile != null then toString client.secretFile else null;
      }) cfg.clients
    )
  );

  provisionScript =
    pkgs.writers.writePython3 "pocket-id-provision-clients"
      {
        flakeIgnore = [
          "E501"
          "W503"
        ];
      }
      ''
        import hashlib
        import json
        import os
        import sys
        import time
        import urllib.error
        import urllib.parse
        import urllib.request
        from pathlib import Path

        BASE_URL = os.environ["POCKET_ID_URL"].rstrip("/")
        API_KEY = Path(os.environ["POCKET_ID_API_KEY_FILE"]).read_text().strip()
        CLIENTS_FILE = Path(os.environ["POCKET_ID_CLIENTS_FILE"])
        STATE_DIR = Path(os.environ["STATE_DIRECTORY"])


        def request(method, path, body=None, allow_404=False):
            url = f"{BASE_URL}{path}"
            data = None
            headers = {"X-API-Key": API_KEY}
            if body is not None:
                data = json.dumps(body).encode("utf-8")
                headers["Content-Type"] = "application/json"
            req = urllib.request.Request(url, data=data, headers=headers, method=method)
            try:
                with urllib.request.urlopen(req, timeout=15) as resp:
                    raw = resp.read()
                    if not raw:
                        return resp.status, None
                    return resp.status, json.loads(raw.decode("utf-8"))
            except urllib.error.HTTPError as err:
                raw = err.read().decode("utf-8", errors="replace")
                if allow_404 and err.code == 404:
                    return 404, None
                raise RuntimeError(f"{method} {path} failed ({err.code}): {raw}") from err


        def wait_for_healthz(timeout=30):
            deadline = time.monotonic() + timeout
            last_err = None
            while time.monotonic() < deadline:
                try:
                    with urllib.request.urlopen(f"{BASE_URL}/healthz", timeout=3) as resp:
                        if 200 <= resp.status < 300:
                            return
                except Exception as err:
                    last_err = err
                time.sleep(0.5)
            raise RuntimeError(f"Pocket ID did not become healthy at {BASE_URL}/healthz: {last_err}")


        def sync_client(client):
            cid = client["id"]
            encoded_id = urllib.parse.quote(cid, safe="")
            payload = {
                "name": client["name"],
                "description": client["description"],
                "callbackURLs": client["callbackURLs"],
                "logoutCallbackURLs": client["logoutCallbackURLs"],
                "isPublic": client["isPublic"],
                "pkceEnabled": client["pkceEnabled"],
                "skipConsent": client["skipConsent"],
                "requiresReauthentication": client["requiresReauthentication"],
                "launchURL": client["launchURL"],
            }

            status, _ = request("GET", f"/api/admin/clients/{encoded_id}", allow_404=True)
            if status == 404:
                create_payload = {"id": cid, **payload}
                request("POST", "/api/admin/clients", create_payload)
                print(f"Created Pocket ID OIDC client '{cid}'")
            else:
                request("PUT", f"/api/admin/clients/{encoded_id}", payload)
                print(f"Updated Pocket ID OIDC client '{cid}'")

            secret_file = client.get("secretFile")
            if client["isPublic"] or not secret_file:
                return

            secret = Path(secret_file).read_text().strip()
            if len(secret) < 16:
                raise RuntimeError(f"Client '{cid}' secret must be at least 16 characters")

            digest = hashlib.sha256(f"{cid}:{secret}".encode("utf-8")).hexdigest()
            state_file = STATE_DIR / f"{cid}.sha256"

            _, existing_secrets = request("GET", f"/api/admin/clients/{encoded_id}/secrets")
            existing_secrets = existing_secrets or []

            already_synced = (
                state_file.exists()
                and state_file.read_text().strip() == digest
                and any(
                    s.get("isActive") and s.get("prefix") and secret.startswith(s["prefix"])
                    for s in existing_secrets
                )
            )
            if already_synced:
                print(f"Secret for Pocket ID OIDC client '{cid}' is already in sync")
                return

            _, created = request("POST", f"/api/admin/clients/{encoded_id}/secrets", {"secret": secret})
            new_secret_id = created["id"]

            for s in existing_secrets:
                old_id = s.get("id")
                if old_id and old_id != new_secret_id:
                    encoded_sid = urllib.parse.quote(old_id, safe="")
                    request("DELETE", f"/api/admin/clients/{encoded_id}/secrets/{encoded_sid}")

            state_file.write_text(digest + "\n")
            print(f"Synced secret for Pocket ID OIDC client '{cid}'")


        def main():
            wait_for_healthz()
            clients = json.loads(CLIENTS_FILE.read_text())
            for client in clients.values():
                sync_client(client)


        if __name__ == "__main__":
            try:
                main()
            except Exception as exc:
                print(f"Error: {exc}", file=sys.stderr)
                sys.exit(1)
      '';

  pocketIdHost = config.services.pocket-id.settings.HOST or "127.0.0.1";
  pocketIdPort = toString (config.services.pocket-id.settings.PORT or 1411);
in
{
  options.my.pocket-id = {
    enable = lib.mkEnableOption "declarative Pocket ID OIDC client provisioning";

    url = lib.mkOption {
      type = lib.types.str;
      default = "http://${pocketIdHost}:${pocketIdPort}";
      defaultText = lib.literalExpression ''"http://''${HOST}:''${PORT}"'';
      description = "Local Pocket ID base URL used by the provisioning service.";
    };

    staticApiKeyFile = lib.mkOption {
      type = lib.types.path;
      description = "Path to the STATIC_API_KEY file passed to Pocket ID and used for client provisioning.";
    };

    clients = lib.mkOption {
      type = lib.types.attrsOf clientSubmodule;
      default = { };
      description = "Declarative OIDC clients to provision in Pocket ID (attr name is the OIDC client ID).";
    };
  };

  config = lib.mkIf cfg.enable {
    services.pocket-id.credentials.STATIC_API_KEY = cfg.staticApiKeyFile;

    systemd.services.pocket-id-provision-clients = lib.mkIf (cfg.clients != { }) {
      description = "Provision declarative Pocket ID OIDC clients";
      after = [ "pocket-id.service" ];
      requires = [ "pocket-id.service" ];
      wantedBy = [ "multi-user.target" ];
      serviceConfig = {
        Type = "oneshot";
        RemainAfterExit = true;
        StateDirectory = "pocket-id-provision";
        Environment = [
          "POCKET_ID_URL=${cfg.url}"
          "POCKET_ID_API_KEY_FILE=${cfg.staticApiKeyFile}"
          "POCKET_ID_CLIENTS_FILE=${clientsJson}"
        ];
        ExecStart = "${provisionScript}";
      };
    };
  };
}
