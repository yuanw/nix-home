# Seeder + (later) arr stack for misfit. Imported by
# nix-home/hosts/misfit/configuration.nix as
# (inputs.nix-home-private + "/modules/arr.nix"). If the preStart hook below ever
# fails to inject the PBKDF2 hash, qBittorrent serves the WebUI *with no
# authentication at all* — do not deploy in that state. 8080 is not on the global
# allow-list (openFirewall is false; the LAN-only accepts are in extraCommands
# below), so a hash-less UI would still be LAN-only, which on this box is not
# acceptable.
#
# The WebUI PBKDF2 hash lives in agenix (qbittorrent-webui-hash.age) and is
# injected into the conf at runtime by the hook — nixflix has no _secret channel
# for serverConfig (see docs/nixflix-migration-plan.org, decision #2). This
# repo stays private, but no credential lives in it any more.
{
  lib,
  pkgs,
  config,
  ...
}:
let
  # The module installs the generated qBittorrent.conf in ExecStartPre, then this
  # runs as root (+) to append the runtime-injected hash. The generated conf has
  # no Password_PBKDF2 key on purpose: the store must never carry it.
  # Store-path everything: the unit's ExecStartPre runs with a minimal PATH,
  # so bare `awk`/`cat` are not on it.
  patchWebUiHash = pkgs.writeShellScript "patch-webui-hash" ''
    set -euo pipefail
    umask 0077
    hash="$(${pkgs.coreutils}/bin/tr -d '\r\n' < ${config.age.secrets.qbittorrent-webui-hash.path})"
    if [ -z "$hash" ]; then
      echo "patch-webui-hash: empty hash in ${config.age.secrets.qbittorrent-webui-hash.path}" >&2
      exit 1
    fi
    conf=/var/lib/qBittorrent/qBittorrent/config/qBittorrent.conf
    HASH="$hash" ${pkgs.gawk}/bin/awk '
      /^WebUI\\Password_PBKDF2=/ { next }
      /^\[Preferences\][ \t]*$/ {
        print
        print "WebUI\\Password_PBKDF2=" ENVIRON["HASH"]
        injected = 1
        next
      }
      { print }
      END { if (!injected) exit 1 }
    ' "$conf" > "$conf.tmp"
    ${pkgs.coreutils}/bin/cat "$conf.tmp" > "$conf"
    ${pkgs.coreutils}/bin/rm "$conf.tmp"
    ${pkgs.coreutils}/bin/chown qbittorrent:media "$conf"
    ${pkgs.coreutils}/bin/chmod 0600 "$conf"
  '';
in
{
  # Everything torrent-related lives on zroot/data, which is outside the
  # ephemeral root that misfit rolls back to @blank every boot. Nothing here may
  # live under /.
  services.qbittorrent = {
    enable = true;

    # No `group` option: nixflix's torrentClients.qbittorrent module sets the
    # primary group to `media` (the same group the seed tree and the library
    # roots are in), so the daemon writes with the group Radarr/Sonarr can
    # hardlink out of the seed tree.  No qbittorrent group exists to set: the
    # module no longer creates one.  The Phase 0 decision against the `data`
    # group still holds (jellyfin's primary gid must not gain write access to
    # the library).  See docs/misfit-torrent.org.
    torrentingPort = 50000; # module default is null -> random port, unseedable
    webuiPort = 8080;
    # openFirewall adds BOTH ports to the global allow-list. 50000 belongs there
    # (incoming peers must reach it from anywhere); 8080 does not -- it is the
    # control plane for a process that can write the media library. Today misfit
    # has no global address (192.168.1.190 + ULA only) so nothing is exposed, but
    # a public IPv6 from the board or a future tailscale link would make the
    # WebUI internet-facing with no config change. Ports are declared below
    # instead, 8080 restricted to the LAN.
    openFirewall = false;

    # Anything changed in the WebUI is overwritten on the next restart: the
    # module installs this generated conf in ExecStartPre whenever serverConfig
    # is non-empty, and it is in restartTriggers, so editing it restarts the
    # daemon by itself.
    serverConfig = {
      LegalNotice.Accepted = true;
      Preferences = {
        Downloads = {
          # Without this the SavePath defaults into the seeder's home, not here.
          SavePath = "/data/torrents";
          TempPathEnabled = true;
          TempPath = "/data/torrents/.incomplete";
          # Don't let a completed torrent's mtime lie to Jellyfin's scanner.
          SetFileDate = false;
        };
        WebUI = {
          Username = "yuan";
          # Password_PBKDF2 intentionally absent: injected at runtime by the
          # patch-webui-hash hook (see the header). It would otherwise be an
          # offline-crackable hash in the Nix store. qBittorrent 5.x format:
          # base64(salt) ":" base64(dk), PBKDF2-HMAC-SHA512, 100000 iterations,
          # 16-byte salt, 64-byte key (src/base/utils/password.cpp at
          # release-5.2.4) — regenerate with the snippet in docs/misfit-torrent.org
          # (Phase 2).
        };
      };

      # NOT a sibling of serverConfig and not under Preferences: serverConfig IS
      # the INI document, so this is the [BitTorrent] section and that is the only
      # place MaxUploads is read from. The legacy `[Preferences] BitTorrent\Session\MaxUploads`
      # key is not migrated by qBittorrent 5.x: the app re-wrote the conf with our
      # line intact but unmanaged, and /api/v2/app/preferences kept reporting
      # max_uploads=20 (the default). Measured on misfit with 5.3.0. The other
      # Downloads\* keys above are fine where they are because those *are* migrated
      # — they come back as `[BitTorrent] Session\DefaultSavePath` etc.
      BitTorrent.Session = {
        # Up cap: misfit is the x86_64 build hub (ssh-ng builder, and Jellyfin
        # lives here too). Not the Harmonia cache — that runs on silver.
        MaxUploads = 50;
        # Re-announce to trackers when ProtonVPN rotates the forwarded port/IP.
        ReannounceWhenAddressChanged = true;
      };
    };
  };

  networking.firewall.allowedTCPPorts = [
    50000 # incoming peers; was opened by openFirewall
  ];
  networking.firewall.allowedUDPPorts = [
    50000 # openFirewall is TCP-only; DHT and most peers want UDP
  ];
  # The WebUI, from the LAN only. Adding a tailscale or VPN link later means
  # adding its subnet here, or the UI stops answering -- the failure is visible
  # (login hangs) and reversible by reverting this line.
  #
  # Do NOT reach for qBittorrent's WebUI\AuthSubnetWhitelist to do this job:
  # isAuthNeeded() in src/webui/webapplication.cpp returns false for a whitelisted
  # address, so it grants the whole LAN passwordless access to the API instead of
  # restricting login to it.
  #
  # Not networking.firewall.extraInputRules either -- that option exists but its
  # own docs say "only works with the nftables based firewall", and misfit runs
  # the iptables backend (no nft binary, iptables 1.8.13 nf_tables). extraCommands
  # is spliced in before the nixos-fw-log-refuse catch-all, so these accept lines
  # are reached.
  networking.firewall.extraCommands = ''
    iptables -w -A nixos-fw -p tcp --dport 8080 -s 192.168.1.0/24 -j nixos-fw-accept
    ip6tables -w -A nixos-fw -p tcp --dport 8080 -s fd9f:a328:9238:d89d::/64 -j nixos-fw-accept
  '';

  # `yuan` is a member of `media` (the seed tree + library roots group) via
  # the public configuration.nix — that is the group-write protected_hardlinks
  # demands for the last-mile `ln`.  The human account is deliberately not
  # declared here: the public block owns it and the full account.
  # `yuanw` is not a NixOS user on misfit (it is declared on silver only),
  # and adding it here would create a half-defined account whose uid could
  # collide with the uid that already owns the imported media library.

  # profileDir must survive the per-boot rollback — same list as Jellyfin's
  # /var/lib/jellyfin. Without it the torrent list is forgotten and WebUI edits
  # reset, and serverConfig re-injection partly hides that.
  environment.persistence."/persistSave".directories = [ "/var/lib/qBittorrent" ];

  # The mount is Before=local-fs.target, so at a real boot the module's tmpfiles
  # rules create profileDir/qBittorrent/config inside it in time. On the single
  # activation that *introduces* the mount they do not: systemd-tmpfiles-setup
  # already ran, at the previous boot, when no such mount existed — leaving a
  # fresh root-owned empty directory and making the module's ExecStartPre
  # (install -Dm600, run as User=qbittorrent) die with EACCES. Measured on
  # misfit 2026-11-01.
  #
  # So the unit creates its own profile directories, as root (`+`), before the
  # upstream ExecStartPre. Idempotent, and it makes the unit independent of when
  # tmpfiles last ran.
  #
  # Every level is named, not just the leaf: `install -d -o X -g X a/b/c` chowns
  # only the operand it is given, so naming just .../config left
  # /var/lib/qBittorrent/qBittorrent root-owned and qBittorrent aborted in
  # Profile::ensureDirectoryExists -> qFatal("Could not create required directory
  # '<profile>/qBittorrent/cache'") because mkpath() could not write there.
  # Measured on misfit 2026-11-01.
  systemd.services.qbittorrent = {
    after = [ "var-lib-qBittorrent.mount" ];
    requires = [ "var-lib-qBittorrent.mount" ];

    # Don't start until /data (zroot/data) is actually mounted. Without this, a
    # boot where the ZFS mount is late or fails lets qbittorrent write the whole
    # download tree into the *root* dataset, where it silently occupies the wrong
    # filesystem and then looks like a mystery 100G of disk. RequiresMountsFor adds
    # the Requires+After edges on data.mount for the path and its parents.
    unitConfig.RequiresMountsFor = [ "/data" ];

    # The seed tree must be GROUP-WRITABLE, not merely readable. With
    # fs.protected_hardlinks = 1 (the default — keep it), hardlinking a file you
    # do not own requires READ **and WRITE** on the source, so a 0644 file owned
    # by qbittorrent cannot be linked by anyone else: `ln` from /data/torrents to
    # /data/Movies failed with "Operation not permitted" (EPERM, not EACCES —
    # which is why a plain permission read of the mode looks fine). That breaks
    # the whole last mile, and a future Radarr's hardlink import with it.
    #
    # So: files land 0664, and the accounts that run `ln` join the group that
    # owns the seed tree (the tmpfiles rule below, group `media`). No service
    # ends up in a human group, and no human group gains write outside the seed
    # tree.
    #
    # What the first deploy measured, though: joining `media` is not enough, and
    # neither is the setgid bit. This unit runs PrivateUsers = true, and a
    # private user namespace maps only the unit's own uid and gid — gid 984 is
    # not nameable inside it, so the kernel silently declines to set it on new
    # files. `touch` as qbittorrent from the host left qbittorrent:media in the
    # 2775 /data/torrents; the same write from inside the unit's namespace left
    # qbittorrent:qbittorrent. And libtorrent renames the finished file into
    # place anyway, which keeps the source's group whatever the directory says.
    # A fresh download therefore arrived as 0664 qbittorrent:qbittorrent, which
    # Radarr cannot hardlink (protected_hardlinks wants write on the file, and
    # it is neither owner nor in that group).
    #
    # Primary group media is what works: it is mapped, every file the daemon
    # creates — including the renamed one — is media, and the arr importers can
    # then link it. Same change on the arr side in
    # nix-home/hosts/misfit/configuration.nix.
    serviceConfig.UMask = "0002";
    # mkForce: the nixpkgs module sets serviceConfig.Group = cfg.group outright
    # (it derives it from the user), and the nixflix user brings group media.
    # Keep the match explicit rather than rely on the merge order.
    serviceConfig.Group = lib.mkForce "media";
    # mkMerge with one order-wrapped definition per hook: a single assignment
    # of a list of two order-wrapped sets makes the unit generator choke on the
    # raw _type="order" sets (it renders each ExecStartPre element with
    # toString).  mkMerge discharges each content into its own definition,
    # which is what the option's merge function then strips and sorts.
    serviceConfig.ExecStartPre = lib.mkMerge [
      (lib.mkBefore [
        (
          "+${pkgs.coreutils}/bin/install -d -m755 -o qbittorrent -g media"
          + " /var/lib/qBittorrent /var/lib/qBittorrent/qBittorrent"
          + " /var/lib/qBittorrent/qBittorrent/config"
        )
      ])
      # Runs after the module's generated-conf install: the store conf carries no
      # Password_PBKDF2, so the hash is appended at runtime from the agenix file.
      (lib.mkAfter [ "+${patchWebUiHash}" ])
    ];
  };

  # The module creates only profileDir (qbittorrent.nix:154-160), never the
  # SavePath. A plain directory under zroot/data, never
  # `zfs create zroot/data/torrents` — a child dataset makes the hardlink
  # imports into /data/Movies impossible.
  #
  # 2775 + group `media`, not 0755 qbittorrent: Radarr/Sonarr hardlink out of
  # here, which needs write on the file (protected_hardlinks) *and* write on the
  # directory (their "delete failed download" path unlinks). The setgid bit is
  # what *would* make new files inherit `media` — it cannot reach them through
  # this daemon's user namespace, so the seeder's primary group carries it
  # instead (see the serviceConfig.Group note above). Files written before either
  # change keep their old group and need the one-time
  # `chgrp -R media /data/torrents && chmod -R g+w /data/torrents`.
  systemd.tmpfiles.rules = [ "d /data/torrents 2775 qbittorrent media - -" ];
}
