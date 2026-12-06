# crux's root is tmpfs, so /var/lib/nixos (the uid/gid map) doesn't survive a
# reboot and NixOS reallocates every unpinned system user's id at boot.  Any
# change to the set of system users -- a nixpkgs upgrade adding one, say --
# then shifts them, and data on tank ends up owned by somebody else (26.11
# gave immich's 995 to fwupd-refresh).  Pin every service whose state lives on
# tank to the ids its data already has.
_: let
  ids = {
    acme = {
      uid = 999;
      gid = 999;
    };
    frigate = {
      uid = 996;
      gid = 996;
    };
    immich = {
      uid = 995;
      gid = 995;
    };
    vaultwarden = {
      uid = 988;
      gid = 983;
    };
  };
in {
  users = {
    users = builtins.mapAttrs (_: id: {inherit (id) uid;}) ids;
    groups = builtins.mapAttrs (_: id: {inherit (id) gid;}) ids;
  };
}
