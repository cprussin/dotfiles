{
  pkgs,
  lib,
  ...
}: let
  printer = {
    name = "circinus";
    location = "Office";
    description = "Epson ET-3760";
    deviceUri = "ipp://circinus.internal.prussin.net/printers/circinus";
    model = "everywhere";
  };
in {
  services.printing.enable = true;
  # cupsd registers each queue's color profile with colord; without it every
  # queue logs `CreateProfile/CreateDevice failed: not activatable`.
  services.colord.enable = true;

  # Not `hardware.printers.ensurePrinters`: since 26.11 that runs in cups'
  # `ExecStartPost`, so a fetch failing before the tunnel is up fails cups
  # itself.  This is the old standalone `ensure-printers` unit, kept here.
  systemd = {
    # `-m everywhere` fetches the queue's capabilities over IPP, which only
    # works once the wireguard tunnel carries traffic.  Don't bound an attempt
    # with `TimeoutStartSec`: cupsd does that fetch in a thread that outlives a
    # killed lpadmin, and a stale one failing after a later attempt succeeded
    # marks the queue it created temporary, so cupsd deletes it.
    services.ensure-printers = {
      description = "Ensure NixOS-configured CUPS printers";
      wantedBy = ["multi-user.target"];
      wants = ["wireguard-prussinnet.target"];
      requires = ["cups.service"];
      after = ["cups.service" "wireguard-prussinnet.target"];
      path = [pkgs.cups];
      serviceConfig = {
        Type = "oneshot";
        RemainAfterExit = true;
      };
      script = ''
        lpadmin -p ${printer.name} -E \
          -v ${printer.deviceUri} \
          -m ${printer.model} \
          -L ${lib.escapeShellArg printer.location} \
          -D ${lib.escapeShellArg printer.description}
        lpadmin -d ${printer.name}
      '';
    };

    # Ordering isn't enough on a laptop: the tunnel's units finish well before
    # wifi has associated and the handshake has landed, so the boot run usually
    # fails.  `RemainAfterExit` leaves the unit active once a run succeeds, so
    # this only fires while it's still failing -- which also covers coming back
    # onto the tunnel long after boot.
    timers.ensure-printers = {
      wantedBy = ["timers.target"];
      timerConfig.OnUnitInactiveSec = "2min";
    };
  };
}
