# The clone helper's script, and the `domicile-sandbox` client that asks it.
# One definition for both sides: domicile-sandbox.nix serves the script on
# its socket, and domicile-ci.nix puts the client on the sandbox runners' PATH
# -- their job-started hook calls `bind`, and a job calls `clone`.
{pkgs}: rec {
  helper = pkgs.writeScript "domicile-sandbox-helper" ''
    #!${pkgs.python3}/bin/python3
    ${builtins.readFile ./domicile-sandbox-helper.py}
  '';

  client = pkgs.writeShellScriptBin "domicile-sandbox" ''
    exec ${helper} ask "$@"
  '';
}
