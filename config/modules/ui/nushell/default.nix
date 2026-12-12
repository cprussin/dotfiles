{pkgs, ...}: {
  home-manager.users.root.imports = [./home.nix];

  nixpkgs.overlays = [
    (_: super: {
      nushell =
        (super.nushell.override {
          additionalFeatures = base: base ++ ["sqlite"];
        }).overrideAttrs (old: {
          # Nushell now completes on a background thread, so keys typed after
          # Tab (e.g. Enter) land before the completion does.  Block instead.
          patches = (old.patches or []) ++ [./blocking-completions.patch];
        });
    })
  ];

  primary-user = {
    home-manager.imports = [./home.nix];
    shell = "${pkgs.nushell}/bin/nu";
  };
}
