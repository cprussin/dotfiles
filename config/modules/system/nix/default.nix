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
    # Its build runs an old yargs that Node 26, unstable's default, can't load.
    # Drop the override once nixpkgs' own zwave-js-server builds.
    zwave-js-server = pkgs-unstable.zwave-js-server.override {
      buildNpmPackage = pkgs-unstable.buildNpmPackage.override {
        nodejs = pkgs-unstable.nodejs_24;
      };
    };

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

    # Stable is months behind, and claude.ai only offers Remote Control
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
      experimental-features = ["flakes" "nix-command"];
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
