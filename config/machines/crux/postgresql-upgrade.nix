# One-shot upgrade of the postgresql 17 cluster to 18, the default for
# stateVersion 26.11.  Runs before postgresql starts and does nothing once
# /var/lib/postgresql/18 exists, so it is safe on every boot.  Remove this
# file once crux has booted on 18.
#
# Copy mode, not `--link`: /var/lib/postgresql/17 is left untouched, so going
# back is pinning `postgresql_17` again.  The new cluster is built in a
# scratch directory and renamed into place only once pg_upgrade succeeds; on
# any failure postgresql (which requires this unit) stays down rather than
# starting on an empty 18.
{
  config,
  lib,
  pkgs,
  ...
}: let
  cfg = config.services.postgresql;
  oldPackage = pkgs.postgresql_17.withPackages cfg.extensions;
  newPackage = cfg.finalPackage;
  oldData = "/var/lib/postgresql/${pkgs.postgresql_17.psqlSchema}";
  newData = "/var/lib/postgresql/${cfg.package.psqlSchema}";
  scratch = "${newData}.upgrading";
  # pg_upgrade starts both servers itself; the extensions immich uses need
  # their libraries preloaded on each.
  preload = lib.concatStringsSep "," (lib.toList (lib.defaultTo [] cfg.settings.shared_preload_libraries));
  serverOpts = lib.optionals (preload != "") (let
    opt = "-c shared_preload_libraries=${preload}";
  in ["--old-options" opt "--new-options" opt]);
in {
  assertions = [
    {
      assertion = cfg.package.psqlSchema == "18";
      message = "machines/crux/postgresql-upgrade.nix upgrades 17 to 18 only; remove it.";
    }
  ];

  systemd.services.postgresql-upgrade = {
    description = "Upgrade the postgresql 17 cluster to 18";
    requiredBy = ["postgresql.service"];
    before = ["postgresql.service"];
    requires = ["import-tank.service"];
    after = ["import-tank.service"];
    unitConfig.ConditionPathExists = ["${oldData}/PG_VERSION" "!${newData}/PG_VERSION"];
    path = [pkgs.util-linux pkgs.coreutils pkgs.gnugrep];
    serviceConfig = {
      Type = "oneshot";
      RemainAfterExit = true;
    };
    script = ''
      set -euo pipefail

      # /var/lib/postgresql has to be on tank, or 18 would land on the tmpfs
      # root and be gone at the next boot.
      fstype=$(findmnt -no FSTYPE -T /var/lib/postgresql)
      if [ "$fstype" != zfs ]; then
        echo "/var/lib/postgresql is on $fstype, not zfs; refusing to upgrade" >&2
        exit 1
      fi

      # An empty 18 (say, provisioned by an earlier start) is fine to replace;
      # anything else is not ours to touch.
      if [ -e ${newData} ]; then
        rmdir ${newData} || {
          echo "${newData} exists and is not empty; refusing to upgrade" >&2
          exit 1
        }
      fi

      rm -rf ${scratch}
      install -d -m 0700 -o postgres -g postgres ${scratch}
      cd ${scratch}

      # pg_upgrade needs matching checksum settings, and 18's initdb turns
      # them on by default where 17's did not.
      if ${oldPackage}/bin/pg_controldata ${oldData} | grep -q '^Data page checksum version:[[:space:]]*0$'; then
        checksums=--no-data-checksums
      else
        checksums=--data-checksums
      fi

      setpriv --reuid=postgres --regid=postgres --init-groups \
        ${newPackage}/bin/initdb -U ${cfg.superUser} "$checksums" \
          ${lib.escapeShellArgs cfg.initdbArgs} -D ${scratch}

      setpriv --reuid=postgres --regid=postgres --init-groups \
        ${newPackage}/bin/pg_upgrade \
          -U ${cfg.superUser} \
          --old-datadir ${oldData} --new-datadir ${scratch} \
          --old-bindir ${oldPackage}/bin --new-bindir ${newPackage}/bin \
          ${lib.escapeShellArgs serverOpts} \
          --jobs "$(nproc)"

      mv -T ${scratch} ${newData}
    '';
  };
}
