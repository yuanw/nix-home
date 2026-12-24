# Forgejo Clan Service

Self-hosted Git forge ([Forgejo](https://forgejo.org/)) modeled as a Clan service with two roles:

- **`server`**: Configures `services.forgejo` (PostgreSQL, Git LFS, Actions, periodic dumps, SSH) and automatically registers with `my.homepage` and `my.uptime-kuma` when present. Opens the configured HTTP port and binds `0.0.0.0` automatically when a remote machine holds the `proxy` role.
- **`proxy`**: Configures `my.caddy.services.<subdomain>` pointing at the `server` machine (`<serverMachine>.lan:<port>`, or `127.0.0.1:<port>` if co-located).

## Creating the initial admin user

With `disableRegistration = true` (default), run on the server host after deploying:

```sh
sudo -u forgejo forgejo-cli admin user create \
  --admin --username yuan --email <email> --password <password>
```
