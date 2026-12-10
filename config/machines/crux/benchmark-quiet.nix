# Keeps crux's own timed jobs off a domicile benchmark night.  The night
# touches `benchmark-night` in its lock notes under /build/locks every minute
# (cprussin/domicile: .github/workflows/benchmarks.yml); while that is fresh,
# these units skip their run (ExecCondition: skipped, not failed) and run at
# their next time after the night.  A backup, a scrub or a tree sync beside
# the night would land in some desktops' measurements and not others', and
# the benchmark's summary refuses to publish a night where one ran.
#
# The ZFS snapshots, firmware-metadata refresh, temporary-file clean-up and
# log rotation pause too: each is small, but the benchmark holds services
# that come and go to under a second of CPU over a launch.  A run already
# under way when the night starts carries on; the night waits for it to end.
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
  quiet = pkgs.writeShellScript "benchmark-quiet.sh" ''
    if [ -f ${beat} ] && [ ! -L ${beat} ]; then
      age=$(( $(${pkgs.coreutils}/bin/date +%s) - $(${pkgs.coreutils}/bin/stat -c %Y ${beat}) ))
      if [ "$age" -ge -60 ] && [ "$age" -le 300 ]; then
        echo "a benchmark night is running on crux: skipping this run" >&2
        exit 1
      fi
    fi
  '';
in {
  systemd.services = lib.genAttrs [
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
  ] (_: {serviceConfig.ExecCondition = "${quiet}";});
}
