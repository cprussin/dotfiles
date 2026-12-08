{
  lib,
  bash,
  python3,
  statix,
  deadnix,
  alejandra,
  colmena,
  vulnix,
  callPackage,
  writeShellScript,
  ...
}:
lib.mkCli "cli" {
  _noAll = true;

  test = {
    lint = "${statix}/bin/statix check .";
    dead-code = "${deadnix}/bin/deadnix --fail .";
    format = "${alejandra}/bin/alejandra --check .";

    # The one shell script on this fleet that is not a few lines inside a unit:
    # it runs unattended for hours and fills 97G, so its decisions are checked
    # rather than read.  statix and deadnix see Nix and nothing else.
    crux-tree-bootstrap = "${bash}/bin/bash ${./config/machines/crux/test-bootstrap-chromium-tree.sh} ${./config/machines/crux/bootstrap-chromium-tree.sh}";

    # The root helper that hands sandboxed CI jobs their clones: every request
    # it refuses is a way out of the sandbox, so those are checked too.
    crux-sandbox-helper = "${python3}/bin/python3 ${./config/machines/crux/test-domicile-sandbox-helper.py} ${./config/machines/crux/domicile-sandbox-helper.py}";

    # How crux tells CI jobs their share of the GPU: the benchmarks' GPU
    # numbers are only as right as its sums.
    crux-gpu-usage = "${python3}/bin/python3 ${./config/machines/crux/test-gpu-usage.py} ${./config/machines/crux/gpu-usage.py}";
  };

  fix = {
    lint = "${statix}/bin/statix fix .";
    dead-code = "${deadnix}/bin/deadnix -e .";
    format = "${alejandra}/bin/alejandra .";
  };

  deploy = "${colmena}/bin/colmena apply";
  check-vulnerabilities = "${vulnix}/bin/vulnix --system";
  iot = callPackage ./iot.nix {};
  systems-test = callPackage ./systems-test.nix {};
  upload-keys = "${colmena}/bin/colmena upload-keys --on crux";
  send-gpg-keys = writeShellScript "upload-gpg-keys" ''
    gpg --keyserver keyserver.ubuntu.com --send-key 0x426ABF93ACE024D0
    gpg --keyserver keys.openpgp.org --send-key 0x426ABF93ACE024D0
    gpg --keyserver pgp.mit.edu --send-key 0x426ABF93ACE024D0
  '';
}
