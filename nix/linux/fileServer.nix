{
  config,
  lib,
  pkgs,
  ...
}: let
  inherit (lib) concatStringsSep mkOption types;
  cfg = config.services.fileServer;
in {
  options.services.fileServer = {
    enable = mkOption {
      description = "Serve files";
      type = types.bool;
      default = true;
    };
    user = mkOption {
      description = "User";
      default = "media";
    };
    group = mkOption {
      description = "Group";
      default = "media";
    };
    transmission.rpcHostWhitelist = mkOption {
      description = "Hosts allowed to access the Transmission RPC/web interface";
      type = types.listOf types.str;
      default = ["localhost"];
    };
    ports = {
      cnid = mkOption {
        type = types.port;
        default = 4700;
      };
      netatalk = mkOption {
        type = types.port;
        default = 548;
      };
      transmission = mkOption {
        type = types.port;
        default = 9091;
      };
    };
  };

  config = {
    # Open ports in the firewall.
    networking.firewall.allowedTCPPorts = [
      cfg.ports.cnid
      cfg.ports.netatalk
    ];
    # networking.firewall.allowedUDPPorts = [ ... ];

    services.transmission = {
      enable = true;
      inherit (cfg) group user;
      package = pkgs.transmission_4;
      webHome = pkgs.flood-for-transmission;
      downloadDirPermissions = "775";
      settings.rpc-host-whitelist = concatStringsSep "," cfg.transmission.rpcHostWhitelist;
      settings.trash-original-torrent-files = true;
    };
    # Only let Transmission talk to the network while Tailscale is up.
    systemd.services.transmission = {
      # Stop with `tailscaled` and don't start before it.
      bindsTo = ["tailscaled.service"];
      after = ["tailscaled.service"];
      serviceConfig = {
        StateDirectoryMode = "775";
        # Refuse to start until Tailscale reports it is connected.
        ExecStartPre = let
          waitForTailscale = pkgs.writeShellScript "wait-for-tailscale" ''
            for _ in $(seq 60); do
              state=$(${lib.getExe config.services.tailscale.package} status --json 2>/dev/null \
                | ${lib.getExe pkgs.jq} -r .BackendState) || true
              [ "$state" = Running ] && exit 0
              sleep 1
            done
            echo "Tailscale is not connected; refusing to start Transmission" >&2
            exit 1
          '';
        in "${waitForTailscale}";
        # Allow only loopback (for the nginx proxy) and the Tailscale interface.
        # If Tailscale disconnects, the exit-node routes disappear and all
        # other traffic is dropped rather than leaving through the LAN.
        RestrictNetworkInterfaces = ["lo" "tailscale0"];
      };
    };
    services.nginx.enable = true;
    services.nginx.virtualHosts.localhost.locations = {
      "/transmission" = {
        proxyPass = "http://localhost:${builtins.toString cfg.ports.transmission}";
        proxyWebsockets = true;
      };
    };

    services.netatalk = {
      enable = true;
      port = cfg.ports.netatalk;
      settings = {
        Global = {
          "admin auth user" = "root";
          "uam list" = "uams_dhx2_pam.so";
        };
        Homes = {
          "basedir regex" = "/home";
        };
      };
    };
  };
}
