# The CI runners' share of the NVIDIA card in /run/gpu-usage/units.json, for
# jobs that can't see it themselves: their PID namespace (domicile-ci.nix,
# PrivatePIDs) hides every process from `nvidia-smi pmon`.  domicile's crux
# benchmarks read their runner unit's share from it.  See gpu-usage.py.
{
  config,
  pkgs,
  ...
}: {
  # Who may read the file: the person, whose runners run the benchmarks.
  # Not the sandboxed pull-request runners: its `others` total follows
  # Frigate's decoders and detector, and so what the cameras see.
  # A static user, not DynamicUser: systemd hands a dynamic user's runtime
  # directory back to the dynamic group as each command starts, so no group
  # of readers could keep it.
  # Pinned beside domicile-ci.nix's: crux's root is tmpfs, so an unpinned
  # system user's arrival would shift other services' ids at the next boot
  # (static-ids.nix).
  users.users.gpu-usage = {
    isSystemUser = true;
    uid = 942;
    group = "gpu-usage";
  };
  users.groups.gpu-usage = {
    gid = 942;
    members = [config.primary-user.name];
  };

  systemd.services.gpu-usage = {
    description = "Each unit's share of the NVIDIA card, for CI jobs";
    wantedBy = ["multi-user.target"];
    serviceConfig = {
      ExecStart = "${pkgs.python3}/bin/python3 -I ${./gpu-usage.py} ${config.hardware.nvidia.package.bin}/bin/nvidia-smi /run/gpu-usage/units.json";
      Restart = "always";
      RestartSec = "5s";

      # The driver lists every user's processes to any user, and a process's
      # cgroup file is world-readable, so this needs no privilege of its own.
      User = "gpu-usage";
      Group = "gpu-usage";
      # gpu-usage:gpu-usage 0750, made afresh on every start.  A reader whose
      # two readings straddle a restart sees the epoch change.
      RuntimeDirectory = "gpu-usage";
      RuntimeDirectoryMode = "0750";

      # /dev/nvidia* are 0666; nvidia-smi opens nothing else.
      PrivateDevices = false;
      DeviceAllow = ["/dev/nvidiactl rw" "/dev/nvidia0 rw"];
      DevicePolicy = "closed";

      # It reads other units' /proc/<pid>/cgroup, so /proc stays whole.
      ProtectProc = "default";

      CapabilityBoundingSet = "";
      NoNewPrivileges = true;
      RemoveIPC = true;
      PrivateNetwork = true;
      PrivateTmp = true;
      ProtectSystem = "strict";
      ProtectHome = true;
      ProtectKernelTunables = true;
      ProtectKernelModules = true;
      ProtectKernelLogs = true;
      ProtectControlGroups = true;
      ProtectClock = true;
      ProtectHostname = true;
      RestrictAddressFamilies = ["AF_UNIX"];
      RestrictNamespaces = true;
      RestrictRealtime = true;
      RestrictSUIDSGID = true;
      LockPersonality = true;
      MemoryDenyWriteExecute = true;
      SystemCallArchitectures = "native";
      SystemCallFilter = ["@system-service" "~@privileged"];
      # A refused call shows as nvidia-smi's error in the journal, not as a
      # crash.
      SystemCallErrorNumber = "EPERM";
    };
  };
}
