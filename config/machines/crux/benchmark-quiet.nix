# Keeps crux's own timed jobs off a domicile benchmark night.  The night
# touches `benchmark-night` in its lock notes under /build/locks every minute
# (cprussin/domicile: .github/workflows/benchmarks.yml); while that is fresh,
# these units skip their run (ExecCondition: skipped, not failed) and run at
# their next time after the night.  A backup, a scrub or a tree sync beside
# the night would land in some desktops' measurements and not others', and
# the benchmark's summary refuses to publish a night where one ran.
#
# The ZFS snapshots, firmware-metadata refresh, temporary-file clean-up, log
# rotation, dynamic DNS update and certificate renewals pause too: each is
# small, but the benchmark holds services that come and go to under a second
# of CPU over a launch.  A run already under way when the night starts
# carries on; the night waits for it to end.
{
  config,
  lib,
  pkgs,
  ...
}: let
  # Only the person's notes (domicile-ci.nix, `lockDir`), never a sandbox
  # runner's, which a pull request writes: one couldn't switch these off.
  # Dated in the last 5 minutes and not in the future.
  beat = "/build/locks/${config.primary-user.name}/benchmark-night";
  # A skip, and anything odd about one, is logged at warning (journald reads
  # the "<4>" prefix), and no night skips them past 26 hours from the
  # heartbeat's creation: a night ends within 23, so a beat older than that
  # is a stray, not a night.
  quiet = pkgs.writeShellScript "benchmark-quiet.sh" ''
    if [ -f ${beat} ] && [ ! -L ${beat} ]; then
      now=$(${pkgs.coreutils}/bin/date +%s)
      # Gone since the test, or unreadable: no night to keep off.
      mtime=$(${pkgs.coreutils}/bin/stat -c %Y ${beat}) || exit 0
      born=$(${pkgs.coreutils}/bin/stat -c %W ${beat}) || exit 0
      age=$(( now - mtime ))
      if [ "$age" -lt -60 ] || [ "$age" -gt 300 ]; then
        exit 0
      fi
      if ! [ "$born" -gt 0 ] 2>/dev/null; then
        echo "<4>${beat} has no birth time: the 26-hour limit can't apply" >&2
      elif [ $(( now - born )) -gt $(( 26 * 3600 )) ]; then
        echo "<4>${beat} has beaten for over 26 hours: running anyway" >&2
        exit 0
      fi
      echo "<4>a benchmark night is running on crux: skipping this run" >&2
      exit 1
    fi
  '';
in {
  # The condition runs with `+`: as root, outside the unit's own user and
  # sandbox, which could otherwise hide /build/locks from it (fwupd-refresh
  # runs as its own user) and so never skip.
  systemd.services = lib.genAttrs ([
      "borgbackup-job-rsync.net"
      "zfs-scrub"
      "zpool-trim"
      "nix-gc"
      "bootstrap-chromium-tree"
      "domicile-sandbox-gc"
      "zfs-snapshot-frequent"
      "zfs-snapshot-hourly"
      "zfs-snapshot-daily"
      "zfs-snapshot-weekly"
      "zfs-snapshot-monthly"
      "fwupd-refresh"
      "systemd-tmpfiles-clean"
      "logrotate"
      # The dynamic DNS update, every minute: the address rarely changes
      # within a night.
      "inadyn"
    ]
    # Each certificate's renewal (its timer runs daily, at a random time).
    ++ map (cert: "acme-order-renew-${cert}") (lib.attrNames config.security.acme.certs))
  (_: {serviceConfig.ExecCondition = "+${quiet}";});
}
