# THE CLONE HELPER: how a sandboxed CI job gets a warm Chromium tree without
# ever writing to one of the trusted ones.
#
# The plan is cprussin/domicile's "Crux isolation design".  In short: crux runs
# every same-repo pull request's code before anything is signed, and until
# now ran it as the primary user, inside the very trees main releases from.
# Trusted runners (`crux`, `crux-two`) are to take only main's own jobs, and
# everything else is to run as a user of its own on ephemeral runners
# (domicile-ci.nix) -- in a ZFS clone of a trusted tree, not the tree.
#
# This file is the root half of that: one socket-activated helper that does
# the three things neither CI user may do for itself.
#
#   snapshot <slot>   a trusted runner, after building: snapshots that tree's
#                     dataset, labelled with the pin it carries.
#   bind ...          a sandbox runner's job-started hook: says which pull
#                     request (or run) this start of the runner is for.
#   clone <pin>       a sandbox job: its own clone of the newest snapshot at
#                     its pin, MOUNTED OVER THAT TREE'S OWN PATH INSIDE THE
#                     RUNNER'S MOUNT NAMESPACE.  `gn gen` writes absolute
#                     paths, so a tree has to be built where it was built;
#                     inside that one unit, /build/trees/tree-N is the clone,
#                     and nothing outside it sees the clone at all.
#
# A pull request keeps its clone across its jobs -- so a second push builds
# incrementally on its own work -- and the timer below destroys it once the
# pull request is closed or has sat idle for a week.  When a new clone would
# not fit, `clone` first destroys the least recently used clones no job holds:
# a clone is only a build cache.  A clone stores only the blocks it changes.
#
# WHO IS ASKING comes from the kernel, never from the request: the socket's
# peer credentials give a uid and a pid, the pid's cgroup names the unit, and
# the unit's InvocationID tells one start from the next.  The script carries
# the rest of the why; test-domicile-sandbox-helper.py drives its decisions,
# and `cli test crux-sandbox-helper` runs that.
{
  config,
  pkgs,
  ...
}: let
  pool = "tank-fast";

  # The datasets chromium-build.nix's setup-chromium-trees.service makes, one
  # per tree slot: ${pool}/chromium/tree-N, mounted at /build/trees/tree-N.
  treesDataset = "${pool}/chromium";

  # Where clones live: OUTSIDE ${pool}/chromium, so a sandbox build can never
  # fill the quota the trusted trees are sized against (chromium-build.nix's
  # arithmetic has no room for it).  Its own quota is what a sandbox job can
  # cost the pool.  The snapshots a clone stands on are a different matter:
  # their held blocks count against ${pool}/chromium, which is why the helper
  # keeps only the newest two per tree and the timer clears clones.
  sandboxDataset = "${pool}/domicile-sandbox";
  sandboxQuota = "200G";

  # What the sandbox user may keep on ${treesDataset} itself -- /build, the
  # dataset the trees are children of: its runner work directories, its
  # /tmp under /build/runner-tmp and its lock notes.  Those count against the
  # trees' quota, and the notes are never emptied, so without this a pull
  # request could leave the trusted builds short of room for good.  A user
  # quota counts only that dataset's own files, not the trees or the clones.
  # Sized for a checkout, a cargo target, a staged release and a link's
  # temporaries, on both sandbox runners at once.
  sandboxUserQuota = "60G";

  socketPath = "/run/domicile-sandbox.sock";

  # The client the runners call: `domicile-sandbox clone <pin>`.
  inherit (import ./domicile-sandbox-client.nix {inherit pkgs;}) client;
  helperScript = (import ./domicile-sandbox-client.nix {inherit pkgs;}).helper;

  helperEnvironment = {
    TREES_DATASET = treesDataset;
    SANDBOX_DATASET = sandboxDataset;
    TREES_ROOT = "/build/trees";
    TRUSTED_USER = config.primary-user.name;
    SANDBOX_USER = "domicile-sandbox";
    # Named by the units domicile-ci.nix declares.  A unit not on these lists
    # is refused whatever user it runs as.
    TRUSTED_UNITS = "github-runner-domicile.service github-runner-domicile-two.service";
    SANDBOX_UNITS = "github-runner-domicile-pr.service github-runner-domicile-pr-two.service";
    STATE_DIR = "/run/domicile-sandbox";
    REPOSITORY = "cprussin/domicile";
    MIN_FREE_GIB = "100";
  };

  helperPath = [config.boot.zfs.package pkgs.util-linux pkgs.coreutils config.systemd.package];
in {
  # Both CI users, so both can reach the socket; nobody else can.
  users.groups.domicile-ci.members = [config.primary-user.name];

  environment.systemPackages = [client];

  systemd = {
    sockets.domicile-sandbox = {
      description = "The domicile CI sandbox's clone helper";
      wantedBy = ["sockets.target"];
      socketConfig = {
        ListenStream = socketPath;
        Accept = true;
        SocketUser = "root";
        SocketGroup = "domicile-ci";
        SocketMode = "0660";
        # One request at a time per caller is all the runners make; these only
        # bound a job that opens connections in a loop.  Per source is per
        # uid on a unix socket, so the sandbox user cannot take the trusted
        # runners' share.
        MaxConnections = 16;
        MaxConnectionsPerSource = 4;
      };
    };

    services = {
      "domicile-sandbox@" = {
        description = "The domicile CI sandbox's clone helper, one request";
        path = helperPath;
        environment = helperEnvironment;
        serviceConfig = {
          ExecStart = helperScript;
          StandardInput = "socket";
          StandardOutput = "socket";
          StandardError = "journal";
          # A first clone's chown walks a whole tree: minutes, not hours.
          RuntimeMaxSec = "30min";
          RuntimeDirectory = "domicile-sandbox";
          RuntimeDirectoryPreserve = true;
          RuntimeDirectoryMode = "0700";
        };
      };

      # The parent dataset clones go under.  Made here, idempotently, rather
      # than by hand, so a rebuilt machine has it; and refused rather than
      # created when ${pool} is not imported, which is what the `zfs list` of
      # the pool itself checks.
      domicile-sandbox-dataset = {
        description = "The dataset domicile's sandbox clones live under";
        wantedBy = ["multi-user.target"];
        after = ["zfs-import.target" "setup-chromium-trees.service"];
        path = helperPath;
        serviceConfig.Type = "oneshot";
        script = ''
          set -eu
          zfs list -H -o name ${pool} >/dev/null
          if ! zfs list -H -o name ${sandboxDataset} >/dev/null 2>&1; then
            zfs create -o mountpoint=none -o canmount=off -o quota=${sandboxQuota} ${sandboxDataset}
          fi
          zfs set quota=${sandboxQuota} ${sandboxDataset}
          zfs set userquota@domicile-sandbox=${sandboxUserQuota} ${treesDataset}
        '';
      };

      domicile-sandbox-gc = {
        description = "Destroy domicile sandbox clones whose pull request is closed";
        path = helperPath;
        environment =
          helperEnvironment
          // {
            SSL_CERT_FILE = "/etc/ssl/certs/ca-certificates.crt";
          };
        serviceConfig = {
          Type = "oneshot";
          ExecStart = "${helperScript} gc";
          RuntimeDirectory = "domicile-sandbox";
          RuntimeDirectoryPreserve = true;
          RuntimeDirectoryMode = "0700";
        };
      };
    };

    timers.domicile-sandbox-gc = {
      wantedBy = ["timers.target"];
      timerConfig = {
        OnCalendar = "hourly";
        RandomizedDelaySec = "10min";
      };
    };
  };
}
