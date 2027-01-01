# Keeps crux's own timed jobs off a domicile benchmark night.  The night's
# trusted `hold crux` job touches `benchmark-night` in the person's lock
# notes under /build/locks every minute while the night's measuring job (on
# a sandboxed runner) runs (cprussin/domicile:
# .github/workflows/benchmarks.yml); while that is fresh,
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
#
# A skipped run isn't made up (a timer's Persistent= only catches up time
# the machine was off): each runs at its next time after the night, so a
# night across the 1st loses that month's snapshot, and a weekly scrub,
# trim or garbage collection waits a week.  The dynamic DNS doesn't update
# through the night.  A certificate's renewal pulled in by its acme-<cert>
# service (a new certificate deployed, or a reboot, mid-night) waits too,
# and nginx serves the placeholder until the next daily renewal.  A unit
# that keeps skipping, each skip within 26 hours of the last, runs anyway
# once it has skipped for 23.5 hours (a night ends within 23), so a beat
# kept fresh for good still lets a backup run about once a day and a daily
# job every other day.  A skip more than 26 hours
# after the unit's last one belongs to a new night and starts a new count,
# so a weekly scrub skipped one Sunday night isn't let run in the middle of
# a later one; under a beat kept fresh for good, such a weekly or monthly
# job doesn't run at all.  A reboot (the records are on tmpfs) starts every
# count again.
#
# The cameras stop too (the person's choice, 2026-12-10: a benchmark is run
# once in a while, and a night without the recorder is a night without its
# load on the card and CPU), and so do Syncthing and Immich (the person's
# choice, 2026-12-15: their scans and jobs burst over the night's
# windows).  A root timer checks the beat every minute: while it is fresh it
# stops each of them that is running, and once the beat goes stale it starts
# again those in its record of what it stopped; one stopped before the night
# stays stopped after it.  (One in that record that was stopped by hand
# during the night is started at its end all the same.)  Below, "the
# cameras" stand for all of them, except where Frigate is named: the night
# flag below keys on Frigate alone.  The beat can be written by any job on
# the person's runners, which take only main's own (domicile-ci.nix), so the
# cameras are guarded against one that keeps it fresh: a stop ends after 24
# hours however fresh the beat is (a night ends within 23), and no new stop
# comes within 20 hours of the last start, so two nights a day can't both
# stop them (a second night then waits for the cameras and fails, unless the
# person stops Frigate by hand).  The records are on tmpfs, so a boot counts
# as a start (by the uptime): a reboot mid-night, which ends that night
# anyway, starts them for 20 hours.  One started during a night (by hand, or
# by a deploy) after this stopped it runs for the rest of it; one that was
# stopped before the night and started during it is stopped again.  The
# benchmark refuses to measure while Frigate runs.  While a night's beat is
# fresh and Frigate is stopped, the check also keeps a flag up that lets
# gpu-usage.nix write the night view, the GPU readings the sandboxed
# measuring job reads.  The check itself, a shell and a few systemctl calls
# each minute, is the same on every desktop's measurements.
{
  config,
  lib,
  pkgs,
  ...
}: let
  # Only the person's notes (domicile-ci.nix, `lockDir`), never a sandbox
  # runner's, which a pull request writes: one couldn't switch these off.
  # Dated in the last 5 minutes and not more than a minute in the future.
  beat = "/build/locks/${config.primary-user.name}/benchmark-night";
  # Root's record of when each unit's current run of skips began.  A unit
  # that skips for over 23.5 hours in a row runs anyway: a night ends within
  # 23, so that is a stray beat, or a job keeping one fresh, not a night.
  # The heartbeat itself can't be the clock: a job can remove and remake
  # it.  The record goes as soon as the unit is let run.
  skips = "/var/lib/benchmark-quiet";
  # Whether a night's beat is fresh, as `quiet` reads it.
  fresh = ''
    fresh() {
      [ -f ${beat} ] && [ ! -L ${beat} ] || return 1
      mtime=$(${pkgs.coreutils}/bin/stat -c %Y ${beat} 2>/dev/null) || return 1
      age=$(( $(${pkgs.coreutils}/bin/date +%s) - mtime ))
      [ "$age" -ge -60 ] && [ "$age" -le 300 ]
    }
  '';
  systemctl = "${config.systemd.package}/bin/systemctl";
  # Raised while a night's beat is fresh and Frigate is stopped (by this or
  # before the night), dropped otherwise: gpu-usage.nix writes its night
  # view, which the sandboxed runner measuring the night reads, only while
  # it is up, since outside a night that view would follow the cameras.
  # Root's alone, on tmpfs: a boot drops it.
  nightFlag = "/run/benchmark-night/cameras-off";
  # Stopped for a night, in this order, and started after in the reverse.
  paused = ["frigate.service" "syncthing.service" "immich-server.service" "immich-machine-learning.service"];
  cameras = pkgs.writeShellScript "benchmark-cameras.sh" ''
    ${fresh}
    units="${lib.concatStringsSep " " paused}"
    stoppedState() {
      state=$(${systemctl} show -p ActiveState --value "$1")
      [ "$state" = inactive ] || [ "$state" = failed ]
    }
    now=$(${pkgs.coreutils}/bin/date +%s)
    # However this check ends, after what it did to Frigate.
    flag() {
      frigate=$(${systemctl} show -p ActiveState --value frigate.service)
      if fresh && { [ "$frigate" = inactive ] || [ "$frigate" = failed ]; }; then
        ${pkgs.coreutils}/bin/touch ${nightFlag}
      else
        ${pkgs.coreutils}/bin/rm -f ${nightFlag}
      fi
    }
    trap flag EXIT
    # Seconds since a record's mtime; a huge number if it can't be read.
    since() {
      mtime=$(${pkgs.coreutils}/bin/stat -c %Y "$1" 2>/dev/null) || mtime=0
      echo $(( now - mtime ))
    }
    # The units this stopped for a night, one per line; when this last
    # started them.  The record's mtime is when the night's first stop
    # came: rewriting it keeps that time, so the 24-hour end holds.
    stopped="${skips}/frigate-stopped"
    started="${skips}/frigate-started"
    ending="${skips}/frigate-ending"
    # Replaces the record with stdin, keeping its mtime if it has one.
    # Written aside and moved in whole: a failed write (a full tmpfs) never
    # leaves an empty record, which would read as an old one meaning Frigate.
    record() {
      kept=""
      if [ -e "$stopped" ]; then
        kept=$(${pkgs.coreutils}/bin/stat -c %Y "$stopped") || exit 1
      fi
      ${pkgs.coreutils}/bin/cat >"$stopped.new" || exit 1
      if [ -n "$kept" ]; then
        ${pkgs.coreutils}/bin/touch -d "@$kept" "$stopped.new" || exit 1
      fi
      ${pkgs.coreutils}/bin/mv "$stopped.new" "$stopped" || exit 1
    }
    # Each listed unit is started; the record keeps only those that failed
    # to (the pool not imported, say), tried again each minute, so one
    # that keeps failing holds none of the others off.  The record of the
    # stop goes only once all of them started.
    start() {
      # Once begun, the night is over for the record: until all of them
      # started, no check falls through to stop any again.
      ${pkgs.coreutils}/bin/touch "$ending" || exit 1
      # The record's own units, in the reverse of the order they stopped.
      list=$(${pkgs.coreutils}/bin/tac "$stopped") || exit 1
      left=""
      for unit in $list; do
        if ${systemctl} start "$unit"; then
          echo "<4>$1: started $unit" >&2
          # Stopping Syncthing stopped the job that applies its settings,
          # which starting Syncthing doesn't bring back.
          if [ "$unit" = syncthing.service ]; then
            # Queued, not waited for: it can take long, and Frigate is next.
            ${systemctl} start --no-block syncthing-init.service || true
          fi
        else
          echo "<4>$1: $unit failed to start, trying again next minute" >&2
          left="$left $unit"
        fi
      done
      if [ -n "$left" ]; then
        # shellcheck disable=SC2086
        printf '%s\n' $left | record || exit 1
        exit 1
      fi
      # Without this record the next check could stop them again at once.
      ${pkgs.coreutils}/bin/touch "$started" || exit 1
      ${pkgs.coreutils}/bin/rm -f "$stopped" "$ending"
      exit 0
    }
    # A record from before it listed its units stopped only Frigate.
    if [ -e "$stopped" ] && [ ! -s "$stopped" ]; then
      echo frigate.service | record || exit 1
    fi
    if [ -e "$stopped" ]; then
      held=$(since "$stopped")
      if [ -e "$ending" ]; then
        start "starting again what a benchmark night stopped"
      elif ! fresh; then
        start "the benchmark night is over"
      elif [ "$held" -lt 0 ] || [ "$held" -gt $(( 24 * 3600 - 300 )) ]; then
        start "the cameras have been off for 24 hours for a benchmark night"
      fi
      # A night under way, which already passed the 20-hour test: on to
      # stop any unit not yet recorded that runs again.
    else
      # A start that ended with no record left has nothing to end.
      ${pkgs.coreutils}/bin/rm -f "$ending"
      fresh || exit 0
      # Not within 20 hours of the last start, or of a boot, which clears
      # the record (a clock stepped back counts as recent).
      ago=$(since "$started")
      read -r uptime _ </proc/uptime
      uptime=''${uptime%.*}
      if [ "$uptime" -lt "$ago" ]; then
        ago=$uptime
      fi
      if [ "$ago" -lt $(( 20 * 3600 )) ]; then
        exit 0
      fi
    fi
    # Each one running, starting, or waiting to restart after a crash:
    # anything but stopped.  One this already stopped this night and that
    # runs again was started by hand (or a deploy), and is left to run.
    # Never stopped without the record that starts it again.
    for unit in $units; do
      stoppedState "$unit" && continue
      if [ -e "$stopped" ] && ${pkgs.gnugrep}/bin/grep -qxF "$unit" "$stopped"; then
        continue
      fi
      list=""
      if [ -e "$stopped" ]; then
        list=$(${pkgs.coreutils}/bin/cat "$stopped") || exit 1
      fi
      { [ -z "$list" ] || printf '%s\n' "$list"; echo "$unit"; } | record || exit 1
      echo "<4>a benchmark night is running on crux: stopping $unit" >&2
      # A stop that fails leaves it recorded and running: it runs on for
      # the night, like one started by hand, and starts nothing at its end.
      ${systemctl} stop "$unit" || echo "<4>stopping $unit failed" >&2
    done
  '';
  # While a night's beat is fresh: each minute, every service or scope
  # whose CPU grew by 0.05 s or more since the last minute (one new or
  # started again since then counts from 0), by name, to a root-only log on
  # crux.  The benchmark's published results mask service names, so this is
  # how a refused window's "another service" is named after the night, from
  # the window's times.  Nothing leaves crux.  On tmpfs like the rest here (a
  # reboot ends the night anyway); past 16 MiB the log moves aside to
  # units.log.old, replacing the one before.  A unit that starts and ends
  # between two minutes isn't seen: its "Consumed ... CPU time" journal line
  # names it.
  unitLog = "${skips}/units.log";
  unitsCpu = pkgs.writeShellScript "benchmark-units-cpu.sh" ''
    ${fresh}
    last="${skips}/units.last"
    if ! fresh; then
      ${pkgs.coreutils}/bin/rm -f "$last"
      exit 0
    fi
    now=$(${pkgs.coreutils}/bin/date +%s)
    # One block per unit, its properties in systemd's order, not -p's.
    ${systemctl} show -p Id -p CPUUsageNSec -p InvocationID '*.service' '*.scope' \
      | ${pkgs.gawk}/bin/awk -v RS= -F '\n' '{
          id = ""; cpu = ""; run = "-"
          for (i = 1; i <= NF; i++) {
            if ($i ~ /^Id=/) id = substr($i, 4)
            if ($i ~ /^CPUUsageNSec=[0-9]+$/) cpu = substr($i, 14)
            if ($i ~ /^InvocationID=./) run = substr($i, 14)
          }
          if (id != "" && cpu != "") print id, cpu, run
        }' >"$last.new" || exit 1
    # Nothing read (systemctl failed): keep the last minute's to compare.
    [ -s "$last.new" ] || exit 1
    if [ -e "$last" ]; then
      size=$(${pkgs.coreutils}/bin/stat -c %s ${unitLog} 2>/dev/null) || size=0
      if [ "$size" -gt $(( 16 * 1024 * 1024 )) ]; then
        ${pkgs.coreutils}/bin/mv ${unitLog} ${unitLog}.old
      fi
      ${pkgs.gawk}/bin/awk -v now="$now" \
        'NR == FNR { before[$1] = $2; run[$1] = $3; next }
         { was = ($1 in before) && run[$1] == $3 ? before[$1] : 0; d = ($2 >= was) ? $2 - was : $2 }
         d >= 50000000 { printf "%s %s %.2f\n", now, $1, d / 1e9 }' \
        "$last" "$last.new" >>${unitLog}
    fi
    ${pkgs.coreutils}/bin/mv "$last.new" "$last"
  '';
  # A skip, and anything odd about one, is logged at warning (journald reads
  # the "<4>" prefix).  $1 is the unit.
  quiet = pkgs.writeShellScript "benchmark-quiet.sh" ''
    since="${skips}/$1"
    # When it last skipped: a run of skips with no skip in its last 26
    # hours was an earlier night's (a weekly job skipped once, its record
    # left until it next ran), and a new night starts its own.
    last="${skips}/$1.last"
    run() {
      ${pkgs.coreutils}/bin/rm -f "$since" "$last"
      exit 0
    }
    [ -f ${beat} ] && [ ! -L ${beat} ] || run
    now=$(${pkgs.coreutils}/bin/date +%s)
    # Gone since the test, or unreadable: no night to keep off.
    mtime=$(${pkgs.coreutils}/bin/stat -c %Y ${beat} 2>/dev/null) || run
    age=$(( now - mtime ))
    if [ "$age" -lt -60 ] || [ "$age" -gt 300 ]; then
      run
    fi
    if [ -e "$since" ]; then
      lastSkip=$(${pkgs.coreutils}/bin/stat -c %Y "$last" 2>/dev/null) || lastSkip=0
      sinceLast=$(( now - lastSkip ))
      if [ "$sinceLast" -gt $(( 26 * 3600 )) ]; then
        ${pkgs.coreutils}/bin/rm -f "$since"
      fi
    fi
    if [ -e "$since" ]; then
      began=$(${pkgs.coreutils}/bin/stat -c %Y "$since") || run
      skipped=$(( now - began ))
      # Negative: the clock stepped back, so how long is unknown.
      if [ "$skipped" -lt 0 ] || [ "$skipped" -gt $(( 23 * 3600 + 1800 )) ]; then
        echo "<4>$1 has skipped for over 23.5 hours for a benchmark night: running anyway" >&2
        run
      fi
    else
      ${pkgs.coreutils}/bin/touch "$since" || run
    fi
    # Without the time of this skip, the next could start a new run of
    # skips: run rather than risk that.
    ${pkgs.coreutils}/bin/touch "$last" || run
    echo "<4>a benchmark night is running on crux: skipping this run" >&2
    exit 1
  '';
in {
  # The condition runs with `+`: as root, outside the unit's own user and
  # sandbox, which could otherwise hide /build/locks from it (fwupd-refresh
  # runs as its own user) and so never skip.
  systemd = {
    services =
      lib.genAttrs ([
          "borgbackup-job-rsync.net"
          "zfs-scrub"
          "zpool-trim"
          # nixpkgs' weekly TRIM of every filesystem, on by default.
          "fstrim"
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
      (name: {serviceConfig.ExecCondition = "+${quiet} ${name}";})
      // {
        benchmark-units-cpu = {
          description = "Log each service's CPU each minute of a domicile benchmark night";
          serviceConfig = {
            Type = "oneshot";
            ExecStart = unitsCpu;
          };
        };
        benchmark-cameras = {
          description = "Stop the cameras for a domicile benchmark night, and start them after";
          serviceConfig = {
            Type = "oneshot";
            ExecStart = cameras;
          };
        };
      };

    timers.benchmark-cameras = {
      wantedBy = ["timers.target"];
      timerConfig = {
        OnCalendar = "minutely";
        AccuracySec = "1s";
      };
    };

    timers.benchmark-units-cpu = {
      wantedBy = ["timers.target"];
      timerConfig = {
        OnCalendar = "minutely";
        AccuracySec = "1s";
      };
    };

    # Root's alone: no job can reset a unit's run of skips.
    tmpfiles.rules = ["d ${skips} 0700 root root -"];
  };
}
