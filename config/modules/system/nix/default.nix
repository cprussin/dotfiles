{
  config,
  pkgs,
  ...
}: let
  pkgs-unstable = import config.flake-inputs.nixpkgs-unstable {
    overlays = [];
    config = import ./nixpkgs-config.nix;
    inherit (pkgs.stdenv.hostPlatform) system;
  };
  unstable-pkgs-overlay = _: _: {
    inherit (pkgs-unstable) bitwig-studio zwave-js-server;

    # Linux builds only exist from unstable on; drop this once stable has one.
    #
    # - Its launcher only picks Wayland when NIXOS_OZONE_WL is set, which
    #   nothing else here sets.
    # - The app self-installs a copy of its desktop entry into
    #   ~/.local/share/applications, where `Exec=chatgpt` finds nothing: the
    #   package is in no profile.
    # - That entry also claims http/https for its in-app browser, which made
    #   it the handler for every web link.
    #
    # Its tectonic and codex fail to build: nixpkgs' cargo setup hook now
    # exports AWS_LC_SYS_USE_SYSTEM=1 (and, for codex, ZSTD_SYS_USE_PKG_CONFIG
    # and more), and they have no such system libraries.  Build tectonic's
    # vendored AWS-LC and use the codex ChatGPT bundles; drop this once
    # nixpkgs fixes them.
    chatgpt =
      (pkgs-unstable.chatgpt.override {
        tectonic-unwrapped = pkgs-unstable.tectonic-unwrapped.overrideAttrs {
          preBuild = "unset AWS_LC_SYS_USE_SYSTEM";
        };
        codex = null;
      })
      .overrideAttrs (old: {
        postFixup =
          old.postFixup
          + ''
            wrapProgram "$out/bin/chatgpt" --set-default NIXOS_OZONE_WL 1
            substituteInPlace "$out"/share/applications/*.desktop \
              --replace-fail "Exec=chatgpt" "Exec=$out/bin/chatgpt" \
              --replace-fail "x-scheme-handler/http;x-scheme-handler/https;" ""
          '';
      });

    # 26.05 is stuck on immich 2.7.5, which upstream stopped updating and
    # nixpkgs marks insecure (CVE-2026-59258, CVE-2026-82272), so crux no
    # longer evaluates at all with it.  immich 3 only reaches nixpkgs with
    # 26.11, and the honest fix is to run 3 rather than to write an exemption
    # for a server nobody is fixing anymore.
    #
    # Only the package moves, not the module.  26.05's `services.immich` and
    # unstable's differ by a `database.package` option nothing here sets, a
    # description, and one env var dropped from the machine-learning worker
    # -- nothing that tracks the major version -- so 26.05's module drives
    # 3.x as it stands.  The two channels also agree on vectorchord 1.1.1, so
    # the postgresql extensions that module installs are the ones this immich
    # asks for.
    #
    # The worker is named here as well as reached through the server's
    # `passthru.machine-learning`.  The unit uses the passthru, so it would
    # follow the server either way; taking the attribute too keeps a
    # `pkgs.immich-machine-learning` built from 26.05's recipe -- patches and
    # all -- from being handed 3.x's source, since it takes both its version
    # and its `src` from whatever `immich` is.
    #
    # Drop all of this when crux moves to 26.11 and stable carries immich 3.
    inherit (pkgs-unstable) immich immich-machine-learning;

    # 26.05 is months behind, and claude.ai only offers Remote Control
    # features the CLI it talks to has.  ui/claude-code's Remote Control service and
    # crux's claude-agent both run this.
    inherit (pkgs-unstable) claude-code;
  };
in {
  nix = {
    channel.enable = false;
    registry.nixpkgs.flake = config.flake-inputs.nixpkgs;
    gc = {
      automatic = true;
      dates = "weekly";
      options = "-d";
    };
    settings = {
      # Domicile's cache holds each commit its `stable` branch moves to, which
      # the `domicile` input pins, so a rebuild downloads Domicile instead of
      # compiling it.
      substituters = [
        "https://packages.domicile-desktop.com/nix"
      ];
      trusted-substituters = [
        "https://nix-community.cachix.org"
      ];
      trusted-public-keys = [
        "nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs="
        # -2 replaces -1 (cprussin/domicile#2829); -1 goes once the cache is re-signed.
        "packages.domicile-desktop.com-2:+TorPPTN/N/cgo1D2/+67rXvOw9VcJXx0Uw3kWaIAqo="
        "packages.domicile-desktop.com-1:iAulr298MtC52WMi2GPI8bqPEvOXHoQtSRAGOo0ny90="
      ];
      experimental-features = "flakes nix-command";
      auto-optimise-store = true;
    };
  };

  nixpkgs = {
    config = import ./nixpkgs-config.nix;
    overlays = [
      unstable-pkgs-overlay
      (import ../../../../pkgs/dircolors-solarized/overlay.nix {
        src = config.flake-inputs.dircolors-solarized;
      })
      (import ../../../../pkgs/pass-with-otp/overlay.nix)
      (import ../../../../pkgs/powerpanel/overlay.nix)
      (import ../../../../pkgs/read-dmarc/overlay.nix)
      (import ../../../../pkgs/sudo-with-insults/overlay.nix)
    ];
  };

  home-manager = {
    useGlobalPkgs = true;
    useUserPackages = true;
  };
  primary-user.home-manager.xdg.configFile."nixpkgs/config.nix".source = ./nixpkgs-config.nix;
}
