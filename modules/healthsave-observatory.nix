{
  config,
  options,
  pkgs,
  lib,
  ...
}:

let
  inherit (lib)
    mkBefore
    mkDefault
    mkEnableOption
    mkIf
    mkOption
    types
    ;
  cfg = config.services.healthsave-observatory;

  # Upstream publishes no package and its compose file does `build: .`, so the
  # release tag is the thing we pin: the Python derivation, the dashboards, the
  # migrations and the analysis config all come from v${version}, one hash.
  version = "1.5.4";
  raw = "https://raw.githubusercontent.com/umutkeltek/healthsave-observatory/v${version}";

  # Upstream's example config: every analysis job off, no LLM egress.
  defaultAnalysisConfig = pkgs.fetchurl {
    url = "${raw}/config.yaml.example";
    hash = "sha256-An0CqFEC4v7AN7m2NOU6oLcLBcdc+ZOCqh5xUbpQ7r4=";
  };

  # The api/worker/migrate Python derivation (packages/healthsave-observatory.nix).
  # Instantiated here rather than taken from pkgs: colmena evaluates this node
  # against hosts/colmena.nix's meta.nixpkgs, which carries no packages/ overlay
  # (only dgx-spark has a nodeNixpkgs entry), while `nix build .#misfit` uses
  # lib/mk-pkgs.nix, which does.  callPackage gives the identical derivation on
  # either path.  Elastic-2.0 is unfree, hence the allowUnfree in both.
  healthsavePkg = pkgs.python313Packages.callPackage ../packages/healthsave-observatory.nix {
    inherit (pkgs) fetchzip;
  };

  # Upstream's grafana provisioning (6 dashboards: overview, heart, sleep,
  # activity, workouts, insights) comes from the same tag as the image. fetchzip
  # strips the archive's single top-level directory. We reuse the *package's*
  # source rather than fetching the tarball a second time, so the dashboards, the
  # plugins, db/migrations and the api/worker code can never come from different
  # releases (the assertion below ties that release to the image tag).
  observatorySrc = healthsavePkg.src;

  # Pinned, not `ps.timescaledb`.  TimescaleDB's loader dlopens
  # $libdir/timescaledb-<version in pg_extension>, so the version the server ships
  # may never run ahead of the version the catalog holds: when nixpkgs rolled
  # 2.31.0 -> 2.32.0, every session in a timescaledb database died on
  # `could not access file "$libdir/timescaledb-2.31.0"`, postgresql-setup's
  # `psql -d postgres` probe retried forever and activation hung (misfit,
  # 2026-11-22).  Upstream pins its own db to timescale/timescaledb:2.17.2-pg16,
  # so nothing asks for the newest release.  Bump by hand, and run
  # `ALTER EXTENSION timescaledb UPDATE;` on the cluster before this lands.
  # shortcut: holds an old extension release, so TSL CVEs need watching by hand.
  timescaledbPinned = pkgs.postgresql_16.withPackages (ps: [
    (ps.timescaledb.overrideAttrs (
      _final: _prev: {
        version = "2.32.0";
        # The pin re-triggers nixpkgs' "is this still broken on pg19?" maintainer
        # warning; pg16 never was, and the version is ours to choose now.
        meta = _prev.meta // {
          broken = false;
        };
        src = pkgs.fetchFromGitHub {
          owner = "timescale";
          repo = "timescaledb";
          tag = "2.32.0";
          hash = "sha256-tOXMk+bRBKEf78TrRPpuMHQZLM2ahq8oyypNuSV/MaE=";
        };
      }
    ))
  ]);

  dbUser = "healthsave";
  dbName = "healthsave";

  # The cluster came from `initdb` inside the container image, which made
  # `healthsave` the superuser and never created a `postgres` role. Peer auth maps
  # OS user -> role, so without it postgresql-setup and any `psql` run as the
  # postgres user fail with `role "postgres" does not exist`. A separate file
  # rather than `-c`: the dollar-quoting survives neither psql's startup queries
  # nor another layer of shell quoting.
  postgresRoleSql = pkgs.writeText "healthsave-db-role.sql" ''
    DO $do$
    BEGIN
      IF NOT EXISTS (SELECT FROM pg_roles WHERE rolname = 'postgres') THEN
        CREATE ROLE postgres SUPERUSER LOGIN;
      END IF;
    END
    $do$;
  '';

  runDir = "/run/healthsave";
  appEnv = "${runDir}/app.env";
  grafanaEnv = "${runDir}/grafana.env";

  # The units start from a python env holding this app and its deps and nothing
  # else. `withPackages`, not the bare derivation: the app is launched as
  # `python -m ...`, so it needs a real interpreter with site-packages populated,
  # and buildPythonPackage (rather than toPythonApplication) is what lets
  # withPackages collect it at all -- see the note in packages/healthsave-observatory.nix.
  healthsavePython = pkgs.python313.withPackages (_ps: [ healthsavePkg ]);

in
{
  options.services.healthsave-observatory = {
    enable = mkEnableOption "HealthSave Observatory (TimescaleDB + FastAPI ingest API + analysis worker, native nixos services)";

    envFile = mkOption {
      type = types.path;
      example = "/run/agenix/healthsave-env";
      description = ''
        Decrypted secret with at least DB_PASSWORD and API_KEY. Read only by the
        env-rendering unit (as root); the api/worker/grafana units get the
        generated copies under ${runDir}.
      '';
    };

    user = mkOption {
      type = types.str;
      default = "healthsave";
      description = ''
        Owns the data dir and the generated env files, and runs the api/worker
        units. The database runs as `postgres`, as everywhere else on nixos.
      '';
    };

    group = mkOption {
      type = types.str;
      default = "healthsave";
    };

    dataDir = mkOption {
      type = types.path;
      default = "/var/lib/healthsave";
      description = "Mountpoint of {option}`dataset`; PGDATA lives in \${dataDir}/pgdata.";
    };

    dataset = mkOption {
      type = types.str;
      default = "zroot/root/persistSave/healthsave";
      description = ''
        ZFS dataset for the data dir. Created idempotently in the initrd (this box
        rolls / back to @blank on every boot, so nothing outside a dataset
        survives) and mounted by a fileSystems entry in stage 2.
      '';
    };

    # Loopback only, the way the container stack was: nothing is published on a
    # LAN interface, and caddy is the only door.
    apiBind = mkOption {
      type = types.str;
      default = "127.0.0.1";
      description = "Address uvicorn binds. Keep loopback; front it with caddy.";
    };

    apiPort = mkOption {
      type = types.port;
      default = 8000;
    };

    dbBind = mkOption {
      type = types.str;
      default = "127.0.0.1";
      description = "postgres listen_addresses.";
    };

    dbPort = mkOption {
      type = types.port;
      default = 5432;
    };

    analysisConfigFile = mkOption {
      type = types.path;
      default = defaultAnalysisConfig;
      description = "config.yaml handed to the api/worker as ANALYSIS_CONFIG (upstream ships every job off).";
    };

    grafana = mkEnableOption "Grafana dashboards over the observatory database (nixpkgs grafana, loopback + caddy)";

    grafanaAdminEnvFile = mkOption {
      type = types.nullOr types.path;
      default = null;
      example = "/run/agenix/healthsave-grafana";
      description = ''
        Env file with GF_SECURITY_ADMIN_USER and GF_SECURITY_ADMIN_PASSWORD. The
        grafana module has no admin_passwordFile-style option, so this goes in as
        a systemd EnvironmentFile; nothing secret lands in the store.
      '';
    };

    grafanaPort = mkOption {
      type = types.port;
      default = 3000;
    };
  };

  config = mkIf cfg.enable (
    lib.mkMerge [
      {
        # The Python derivation carries its own version + tarball hash; if it ever
        # disagrees with the tag this module fetches its source from, fail activation
        # rather than serve the dashboards from one release and the api/worker from
        # another.
        assertions = [
          {
            assertion = healthsavePkg.version == version;
            message = "packages/healthsave-observatory.nix is not on services.healthsave-observatory's release v${version}";
          }
        ];

        # Native, not containerised.  The containers existed only because rootless
        # podman/netavark on this nixpkgs (5.8.9) was measured broken both ways — a
        # `--network=host` client could not reach the db's loopback, and a client on a
        # private netavark bridge timed out on TCP while DNS resolved and postgres
        # accepted on its own eth0 — and running them rootful to work around that put a
        # PHI workload on root.  Native deletes the runtime and the privilege together.
        services.postgresql = {
          enable = true;

          # The extension the container image baked in, from postgresql_16's own
          # package set.  `withPackages`, not `pkgs.timescaledb` directly: the latter is
          # the bare extension and has no `psqlSchema`, which the postgresql module
          # reads (measured: "attribute 'psqlSchema' missing").
          # Pinned above rather than `ps.timescaledb`, so a nixpkgs bump cannot
          # orphan the cluster's catalog version.
          package = timescaledbPinned;

          # In place on the 62 MB the container left behind: same PG major (16), so the
          # cluster opens where it was and the plan's dump/restore step collapsed to a
          # timescaledb version roll-forward.  The tree arrives owned by the image's
          # uid 70, which healthsave-db-adopt hands to `postgres` before the first
          # start.
          dataDir = "${cfg.dataDir}/pgdata";

          settings = {
            # The image baked this in.  Without it create_hypertable fails, and the
            # failure looks like a schema bug rather than a missing preload.
            shared_preload_libraries = "timescaledb";
            # mkDefault: the postgresql module already mkDefaults listen_addresses to
            # "localhost", and two equal-priority definitions are an eval error.
            listen_addresses = mkDefault cfg.dbBind;
            port = mkDefault cfg.dbPort;
          };
        };

        # Both loopback methods stated explicitly, because nixpkgs' default is `md5`
        # and a PG16 role stores a scram-sha-256 verifier — an md5 rule cannot
        # authenticate against that, so the api's TCP connection would die with
        # "password authentication failed".  The role was created by the container
        # entrypoint and only one of the two verifiers can match; which one is visible
        # with `select substring(rolpassword,1,14) from pg_authid`, and the loser can
        # then be deleted.  Socket stays `peer` via the nixos default, which is how the
        # units below and any administration connect.
        services.postgresql.authentication = mkBefore ''
          host    ${dbName} ${dbUser}  127.0.0.1/32  scram-sha-256
          host    ${dbName} ${dbUser}  127.0.0.1/32  md5
          host    ${dbName} ${dbUser}  ::1/128       scram-sha-256
          host    ${dbName} ${dbUser}  ::1/128       md5
        '';

        # Both already exist inside the PGDATA; these make a rebuilt dataset come up
        # with the same shape and are no-ops otherwise.
        services.postgresql.ensureUsers = [
          {
            name = dbUser;
            ensureDBOwnership = true;
          }
        ];
        services.postgresql.ensureDatabases = [ dbName ];

        # The container was killed, not shut down: the tree is 0700 and owned by the
        # image's uid 70, which the nixos `postgres` user cannot read, and its
        # postmaster.pid is days stale (postgres refuses to start if that pid has been
        # reused).  Both are one-shot fixes; the ownership test is what keeps this from
        # ever chowning behind a running server's back.
        systemd.services.healthsave-db-adopt = {
          description = "Hand the healthsave PGDATA to the postgres user";
          wantedBy = [ "multi-user.target" ];
          after = [ "healthsave-env.service" ];
          requires = [ "healthsave-env.service" ];
          before = [ "postgresql.service" ];
          serviceConfig = {
            Type = "oneshot";
            RemainAfterExit = true;
            ExecStart = pkgs.writeShellScript "healthsave-db-adopt" ''
              set -eu
              pgdata=${cfg.dataDir}/pgdata
              if [ "$(stat -c %U "$pgdata")" != postgres ]; then
                chown -R postgres:postgres "$pgdata"
              fi
              chmod 700 "$pgdata"
              rm -f "$pgdata/postmaster.pid"            # container was killed, not stopped
            '';
          };
        };

        # `initdb` never ran here, so two things the NixOS postgresql machinery takes
        # for granted are missing from this cluster: a `postgres` superuser role (see
        # postgresRoleSql), and an extension that is current in *every* database -- the
        # image's entrypoint installed timescaledb into template1, so `postgres` and
        # `template1` each carry their own version. A stale one in `postgres` is the
        # nasty one: postgresql-setup's readiness probe is `psql -d postgres` with
        # stderr sent to /dev/null, so it retries forever and activation hangs instead
        # of failing.
        #
        # The roll-forward has to be the first statement of a session, so each database
        # gets its own psql, and `-X` keeps psql's startup queries from loading the old
        # library first -- timescaledb then refuses with "cannot be updated after the
        # old version has already been loaded".
        #
        # Runs as `healthsave`, not `postgres`: this unit creates the postgres role, so
        # it cannot depend on it. Peer auth over the socket either way, so no password
        # in the store or on a command line. `ALTER EXTENSION ... UPDATE` is a no-op
        # once current, which makes it safe on every activation including a nixpkgs bump.
        systemd.services.healthsave-db-upgrade = {
          description = "Roll the timescaledb extension forward";
          wantedBy = [ "multi-user.target" ];
          after = [ "postgresql.service" ];
          requires = [ "postgresql.service" ];
          # Before setup, whose `psql -d postgres` probe otherwise spins on a stale catalog.
          before = [ "postgresql-setup.service" ];
          serviceConfig = {
            Type = "oneshot";
            RemainAfterExit = true;
            User = cfg.user;
            ExecStart = pkgs.writeShellScript "healthsave-db-upgrade" ''
              set -eu
              PSQL="${config.services.postgresql.package}/bin/psql -X -q -h /run/postgresql -v ON_ERROR_STOP=1"
              $PSQL -d ${dbName} -f ${postgresRoleSql}
              for db in $($PSQL -d ${dbName} -Atc "select datname from pg_database where datname <> 'template0' order by 1"); do
                if [ -n "$($PSQL -d "$db" -Atc "select 1 from pg_extension where extname = 'timescaledb'")" ]; then
                  $PSQL -d "$db" -c 'ALTER EXTENSION timescaledb UPDATE;'
                fi
              done
            '';
          };
        };

        # Dirs are created here rather than by a tmpfiles rule: activation does not
        # re-run systemd-tmpfiles-setup for a freshly added rule. DB_PASSWORD lives in
        # one place — DATABASE_URL (asyncpg, for api/worker/migrate) is derived from it
        # here instead of being pasted into the secret twice.
        systemd.services.healthsave-env = {
          description = "HealthSave Observatory directories and environment files";
          # app.env is `cat` of the secret plus a derived DATABASE_URL, so a re-encrypted
          # secret must re-run this unit or the apps keep reading yesterday's copy. Neither
          # /run/agenix/<name> nor ${appEnv} works as a trigger -- both are stable paths --
          # so key on the .age file itself, which is a content-hashed store path.
          restartTriggers = [ config.age.secrets.healthsave-env.file ];
          wantedBy = [ "multi-user.target" ];
          serviceConfig = {
            Type = "oneshot";
            RemainAfterExit = true;
            ExecStart = pkgs.writeShellScript "healthsave-env" ''
              set -eu
              # install -d also fixes ownership on a fresh dataset mount, which
              # arrives root:root from `zfs create`. PGDATA's own ownership is the
              # adopt unit's business, not this one's.
              #
              # 0711, not the 0750 you would give a service home: postgresql.service
              # runs User=postgres and has to *reach* ${cfg.dataDir}/pgdata, and a
              # 0750 group-only directory gives it no traverse bit -- measured as
              # pre-start dying on its first command, `rm -f .../pgdata/*.conf`,
              # with EACCES, then postgresql hitting start-limit-hit. Traverse
              # rather than membership: adding postgres to ${cfg.group} would work
              # too, but it hands postgres (and every future member) the group read
              # bit over a PHI dataset, where all it needs is to walk through. The
              # entries below stay 0700 -- pgdata belongs to postgres, the rest to
              # ${cfg.user} -- so the extra x bit leaks path names, nothing more.
              install -d -m 0711 -o ${cfg.user} -g ${cfg.group} ${cfg.dataDir}
              install -d -m 0700 ${cfg.dataDir}/pgdata
              . ${cfg.envFile}
              install -d -m 700 ${runDir}
              {
                cat ${cfg.envFile}
                # A hand-edited secret need not end in a newline, and `agenix -e` will
                # happily save it that way. Without this separator the DATABASE_URL below
                # lands on the secret's last line -- measured as
                # `ANALYSIS_ENABLED=trueDATABASE_URL=postgresql+asyncpg://...`, which loses
                # both keys and left migrate dying on "DATABASE_URL not set".
                printf '\n'
                printf 'DATABASE_URL=postgresql+asyncpg://%s:%s@%s:%s/%s\n' \
                  '${dbUser}' "$DB_PASSWORD" '${cfg.dbBind}' '${toString cfg.dbPort}' '${dbName}'
              } > ${appEnv}
              # Fail at activation rather than in whichever unit reads it first.
              grep -q '^DATABASE_URL=' ${appEnv}
              printf 'DB_PASSWORD=%s\nHDH_GRAFANA_DATASOURCE_URL=%s:%s\n' \
                "$DB_PASSWORD" '${cfg.dbBind}' '${toString cfg.dbPort}' > ${grafanaEnv}
              chmod 600 ${appEnv} ${grafanaEnv}
              chown ${cfg.user}:${cfg.group} ${appEnv} ${grafanaEnv}
            '';
          };
        };

        # The three app processes. Upstream's compose units are the reference (same
        # commands, same env), minus the image: `migrate` applies db/migrations/*.sql,
        # `api` is the FastAPI ingest surface caddy fronts, `worker` is the only home
        # of scheduled analysis. All of them read DATABASE_URL from app.env.
        #
        # One sandbox for all three. Nothing here writes outside /tmp -- uvicorn spills
        # multipart bulk-sync uploads there, and the storage backend defaults to
        # postgres (apps/api/server/ingestion/registry.py:132) -- so the rest of the
        # filesystem is closed to a PHI workload. ProtectHome covers /home, /root and
        # /run/user only; the data dir under /var/lib stays reachable, which is what
        # the units need to read ANALYSIS_CONFIG-adjacent files, and pgdata inside it
        # is 0700 postgres, so it is not readable from here.
        systemd.services.healthsave-migrate = {
          description = "Apply HealthSave Observatory schema migrations";
          wantedBy = [ "multi-user.target" ];
          # After setup, not just postgresql: setup is what creates the db and role a
          # rebuilt dataset would be missing. After the roll-forward, because a
          # migration touching a hypertable needs the extension current.
          after = [
            "healthsave-env.service"
            "healthsave-db-upgrade.service"
            "postgresql-setup.service"
          ];
          requires = [
            "healthsave-env.service"
            "healthsave-db-upgrade.service"
            "postgresql-setup.service"
          ];
          # The api and worker must not answer from a schema that is behind.
          before = [
            "healthsave-api.service"
            "healthsave-worker.service"
          ];
          serviceConfig = {
            Type = "oneshot";
            RemainAfterExit = true;
            # `scripts` sits at the tarball root, outside every setuptools `where`
            # root, so it is the one package never installed (see pythonImportsCheck
            # in packages/healthsave-observatory.nix): `python -m scripts.migrate`
            # resolves only with the source tree as cwd. Read-only cwd is fine -- it
            # reads db/migrations/*.sql and writes nothing.
            WorkingDirectory = "${healthsavePkg.src}";
            User = cfg.user;
            Group = cfg.group;
            EnvironmentFile = appEnv;
            UMask = "0077";
            NoNewPrivileges = true;
            ProtectSystem = "strict";
            ProtectHome = true;
            PrivateTmp = true;
            ExecStart = "${healthsavePython}/bin/python -m scripts.migrate";
          };
        };

        systemd.services.healthsave-api = {
          description = "HealthSave Observatory ingest API";
          # Restart with the env unit, which After=/Requires= order ahead of this one, so
          # the new process always execs after app.env was regenerated.
          restartTriggers = [ config.age.secrets.healthsave-env.file ];
          wantedBy = [ "multi-user.target" ];
          after = [
            "healthsave-env.service"
            "healthsave-migrate.service"
            "postgresql.service"
            "network-online.target"
          ];
          requires = [
            "healthsave-env.service"
            "healthsave-migrate.service"
          ];
          serviceConfig = {
            # The api reads ANALYSIS_CONFIG in its lifespan (apps/api/server/main.py:126)
            # and dies without it, so this is not just the worker's business. Store path,
            # world-readable, and upstream's default is every job off with no LLM egress.
            Environment = [
              "ANALYSIS_CONFIG=${cfg.analysisConfigFile}"
              # apps/api/server/api/deps.py:20 fails *open* -- ingest and every read
              # route -- if API_KEY is blank and ALLOW_NO_AUTH says yes, which is what
              # upstream's compose sets for the zero-config demo. This box publishes
              # healthsave.yuanw.me to the internet through caddy, so open mode is not
              # a thing a stale secret can quietly turn on.
              "ALLOW_NO_AUTH=false"
            ];
            EnvironmentFile = appEnv;
            # --no-access-log: uvicorn's access log would put request paths -- metric
            # ids, sync run ids -- into the journal, where journalctl and any journal
            # shipper read them. Caddy already logs the requests, and PHI does not
            # need a second copy in a second place.
            ExecStart = "${healthsavePython}/bin/python -m uvicorn server:app --host ${cfg.apiBind} --port ${toString cfg.apiPort} --no-access-log";
            User = cfg.user;
            Group = cfg.group;
            Restart = "always";
            RestartSec = "5s";
            UMask = "0077";
            NoNewPrivileges = true;
            ProtectSystem = "strict";
            ProtectHome = true;
            PrivateTmp = true;
            ProtectKernelTunables = true;
            ProtectKernelModules = true;
            ProtectControlGroups = true;
            LockPersonality = true;
            RestrictSUIDSGID = true;
            # loopback bind + postgres over loopback; AF_INET6 for a v6 dbBind, and
            # for the LLM egress that stays off by default but can be turned on.
            RestrictAddressFamilies = [
              "AF_UNIX"
              "AF_INET"
              "AF_INET6"
            ];
          };
        };

        systemd.services.healthsave-worker = {
          description = "HealthSave Observatory analysis worker and source polls";
          restartTriggers = [ config.age.secrets.healthsave-env.file ];
          wantedBy = [ "multi-user.target" ];
          after = [
            "healthsave-env.service"
            "healthsave-migrate.service"
            "postgresql.service"
            "network-online.target"
          ];
          requires = [
            "healthsave-env.service"
            "healthsave-migrate.service"
          ];
          serviceConfig = {
            # Same file the api gets: the jobs it registers and the insights the api
            # serves have to come from one config, and upstream's default leaves every
            # job off (ANALYSIS_*_ENABLED in the secret flips them).
            Environment = [ "ANALYSIS_CONFIG=${cfg.analysisConfigFile}" ];
            EnvironmentFile = appEnv;
            # `worker.main` is the only home of scheduled work in the v2 layout; the api
            # no longer starts a scheduler. With every job off and no *_POLL_CRON set it
            # starts an empty scheduler and waits for SIGTERM, so it is harmless idle.
            ExecStart = "${healthsavePython}/bin/python -m worker.main";
            User = cfg.user;
            Group = cfg.group;
            Restart = "always";
            RestartSec = "5s";
            UMask = "0077";
            NoNewPrivileges = true;
            ProtectSystem = "strict";
            ProtectHome = true;
            PrivateTmp = true;
            ProtectKernelTunables = true;
            ProtectKernelModules = true;
            ProtectControlGroups = true;
            LockPersonality = true;
            RestrictSUIDSGID = true;
            RestrictAddressFamilies = [
              "AF_UNIX"
              "AF_INET"
              "AF_INET6"
            ];
          };
        };

        # nixpkgs grafana rather than upstream's container: the only thing that
        users.groups.${cfg.group} = { };
        users.users.${cfg.user} = {
          isSystemUser = true;
          group = cfg.group;
          home = cfg.dataDir;
        };

        fileSystems.${cfg.dataDir} = {
          device = cfg.dataset;
          fsType = "zfs";
        };

        # Same neighbourhood as the zfs-rollback unit in hosts/misfit/configuration.nix:
        # the dataset has to exist before stage 2 mounts it.
        boot.initrd.systemd.services."zfs-create-healthsave" = {
          description = "Create ${cfg.dataset}";
          wantedBy = [ "initrd.target" ];
          requires = [ "zfs-rollback.service" ];
          after = [ "zfs-rollback.service" ];
          before = [ "sysroot.mount" ];
          unitConfig.DefaultDependencies = "no";
          serviceConfig.Type = "oneshot";
          path = [ config.boot.zfs.package ];
          script = ''
            zfs create -p -o mountpoint=legacy ${cfg.dataset} || true
          '';
        };

        # nixpkgs grafana rather than upstream's container: the only thing that
        # surface needs is a postgres connection, and the repo's dashboards are plain
        # JSON files that the module can provision straight off the store.
        services.grafana = mkIf cfg.grafana {
          enable = true;
          settings = {
            server = {
              http_addr = "127.0.0.1";
              http_port = cfg.grafanaPort;
              domain = "grafana.yuanw.me";
              root_url = "https://%(domain)s/";
            };
            analytics = {
              reporting_enabled = false;
              check_for_updates = false;
              check_for_plugin_updates = false;
            };
          };
          provision.datasources.settings.datasources = [
            {
              name = "HealthSave";
              uid = "healthsave-pg";
              type = "postgres";
              # expanded by grafana from the unit's EnvironmentFiles
              url = "\${HDH_GRAFANA_DATASOURCE_URL}";
              user = dbUser;
              secureJsonData.password = "\${DB_PASSWORD}";
              jsonData = {
                database = dbName;
                sslmode = "disable";
                timescaledb = true;
                postgresVersion = 1600;
              };
              isDefault = true;
              editable = true;
            }
          ];
          provision.dashboards.path = "${observatorySrc}/deploy/grafana/dashboards";
        };

        systemd.services.grafana = mkIf cfg.grafana {
          after = [ "healthsave-env.service" ];
          requires = [ "healthsave-env.service" ];
          # grafana reads these before dropping to its own user, so they can stay
          # root-owned 0600
          serviceConfig.EnvironmentFiles = [
            cfg.grafanaAdminEnvFile
            grafanaEnv
          ];
        };
      }
      (lib.optionalAttrs (options ? my && options.my ? caddy) {
        # HealthSave Observatory API: the HealthSave iOS app's Server Sync URL is
        # https://healthsave.yuanw.me (internet-reachable, gated by API_KEY in
        # envFile). /metrics is unauthenticated by design upstream, so it stays on
        # the box.
        my.caddy.services.healthsave = {
          host = cfg.apiBind;
          port = cfg.apiPort;
          extraConfig = ''
            @metrics path /metrics /metrics/*
            respond @metrics "forbidden" 403
            @root path /
            rewrite @root /health
          '';
        };
      })
    ]
  );
}
