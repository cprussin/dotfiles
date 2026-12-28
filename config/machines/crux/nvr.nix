{
  pkgs,
  config,
  lib,
  ...
}: let
  passwords = pkgs.callPackage ../../../lib/passwords.nix {};
  network = pkgs.callPackage ../../../lib/network.nix {};
  # Pull requests' CI jobs (domicile-ci.nix) share crux's network, and so do
  # the fixed-output builds they can ask the nix daemon for.  None of these ask
  # for a password: mosquitto, go2rtc (api, rtsp, webrtc), Frigate (admin port,
  # backend, websocket, jsmpeg), and Home Assistant's own go2rtc.
  privatePorts = "1883,1984,8554,8555,5000,5001,5002,8082,18554";
  removePrivatePorts = ''
    iptables -w -D OUTPUT -o lo -j private-ports 2>/dev/null || true
    iptables -w -F private-ports 2>/dev/null || true
    iptables -w -X private-ports 2>/dev/null || true
  '';
in {
  deployment.keys = {
    "eyes.internal.prussin.net.crt" = {
      inherit (config.users.users.nginx) group;
      keyCommand = passwords.getFullPassword "Connor/Infrastructure/ssl/eyes.internal.prussin.net/cert";
      user = config.users.users.nginx.name;
    };

    "eyes.internal.prussin.net.key" = {
      inherit (config.users.users.nginx) group;
      keyCommand = passwords.getFullPassword "Connor/Infrastructure/ssl/eyes.internal.prussin.net/key";
      user = config.users.users.nginx.name;
    };
  };

  networking.firewall = {
    interfaces.prussinnet.allowedTCPPorts = [80 443];
    extraCommands = ''
      ${removePrivatePorts}
      iptables -w -N private-ports
      iptables -w -A private-ports -p tcp -m multiport --dports ${privatePorts} -m owner --uid-owner ${config.users.users.domicile-sandbox.name} -j REJECT
      iptables -w -A private-ports -p tcp -m multiport --dports ${privatePorts} -m owner --gid-owner ${config.users.groups.nixbld.name} -j REJECT
      iptables -w -A OUTPUT -o lo -j private-ports
    '';
    extraStopCommands = removePrivatePorts;
  };

  services = {
    frigate = {
      enable = true;
      hostname = "eyes.internal.prussin.net";

      settings = {
        ffmpeg.hwaccel_args = "preset-nvidia";
        mqtt = {
          enabled = true;
          host = "127.0.0.1";
        };

        # Frigate doesn't run go2rtc itself here; this is how it and the Home
        # Assistant integration learn which cameras can be streamed live.
        go2rtc.streams = config.services.go2rtc.settings.streams;

        record = {
          enabled = true;
          retain = {
            days = 7;
            mode = "all";
          };
        };

        cameras = {
          "backyard".ffmpeg.inputs = [
            {
              path = "rtsp://${network.home.camera-backyard.address}:554/h264Preview_01_sub";
              roles = ["audio" "detect" "record"];
            }
          ];
          "driveway".ffmpeg.inputs = [
            {
              path = "rtsp://${network.home.camera-driveway.address}/h264Preview_01_sub";
              roles = ["audio" "detect" "record"];
            }
          ];
          "front-door".ffmpeg.inputs = [
            {
              path = "rtsp://${network.home.camera-front-door.address}/h264Preview_01_sub";
              roles = ["audio" "detect" "record"];
            }
          ];
          "front-steps".ffmpeg.inputs = [
            {
              path = "rtsp://${network.home.camera-front-steps.address}/h264Preview_01_sub";
              roles = ["audio" "detect" "record"];
            }
          ];
          "garage".ffmpeg.inputs = [
            {
              path = "rtsp://${network.home.camera-garage.address}/h264Preview_01_sub";
              roles = ["audio" "detect" "record"];
            }
          ];
          "grill".ffmpeg.inputs = [
            {
              path = "rtsp://${network.home.camera-grill.address}/h264Preview_01_sub";
              roles = ["audio" "detect" "record"];
            }
          ];
          "laundry-door".ffmpeg.inputs = [
            {
              path = "rtsp://${network.home.camera-laundry-door.address}/h264Preview_01_sub";
              roles = ["audio" "detect" "record"];
            }
          ];
          "side".ffmpeg.inputs = [
            {
              path = "rtsp://${network.home.camera-side.address}/h264Preview_01_sub";
              roles = ["audio" "detect" "record"];
            }
          ];
        };
      };
    };

    # Live view, for Frigate's UI and Home Assistant.  It only connects to a
    # camera while someone is watching; recording doesn't go through it.
    go2rtc = {
      enable = true;
      settings = {
        # Leaves out the modules that run commands, like ffmpeg, since anyone
        # who can reach the api can add streams.
        app.modules = ["api" "ws" "rtsp" "webrtc" "mp4"];
        api.listen = "127.0.0.1:1984";
        rtsp.listen = "127.0.0.1:8554";
        webrtc.listen = "127.0.0.1:8555";
        streams =
          lib.mapAttrs
          (_: camera: map (input: input.path) camera.ffmpeg.inputs)
          config.services.frigate.settings.cameras;
      };
    };

    # Carries Frigate's events and camera states to Home Assistant.
    mosquitto = {
      enable = true;
      persistence = false;
      listeners = [
        {
          address = "127.0.0.1";
          omitPasswordAuth = true;
          settings.listener_allow_anonymous = true;
          acl = ["topic readwrite #"];
        }
      ];
    };

    nginx.virtualHosts."eyes.internal.prussin.net" = {
      listenAddresses = ["[${network.wireguard6.crux.address}]" "${network.wireguard4.crux.address}"];
      sslCertificate = "/run/keys/eyes.internal.prussin.net.crt";
      sslCertificateKey = "/run/keys/eyes.internal.prussin.net.key";
      forceSSL = true;
    };
  };

  systemd.services = {
    frigate = {
      requires = ["import-tank.service"];
      after = ["import-tank.service"];
    };
    nginx = {
      after = [
        "eyes.internal.prussin.net.crt-key.service"
        "eyes.internal.prussin.net.key-key.service"
      ];
      requires = [
        "eyes.internal.prussin.net.crt-key.service"
        "eyes.internal.prussin.net.key-key.service"
      ];
    };
  };
}
