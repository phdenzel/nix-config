{
  config,
  lib,
  ...
}:
with lib; let
  cfg = config.zhaw;
in {
  imports = [./vpn-zhaw.nix];

  options.zhaw = {
    hostName = mkOption {
      description = "Hostname reported to the ZHAW network (Wi-Fi and VPN) and nowhere else.";
      type = types.str;
    };
    user = mkOption {
      description = "Username whose ZHAW Wi-Fi login is used.";
      type = types.str;
      default = "phdenzel";
    };
  };

  config = {
    networking.networkmanager = {
      connectionConfig."ipv4.dhcp-send-hostname" = 0;
      ensureProfiles = {
        environmentFiles = [config.sops.templates."zhaw-wifi.env".path];
        profiles.ZHAW = {
          connection = {
            id = "ZHAW";
            type = "wifi";
          };
          wifi = {
            mode = "infrastructure";
            ssid = "ZHAW";
          };
          wifi-security.key-mgmt = "wpa-eap";
          "802-1x" = {
            eap = "peap;";
            identity = "$ZHAW_IDENTITY";
            password = "$ZHAW_PASSWORD";
            phase2-auth = "mschapv2";
          };
          ipv4 = {
            method = "auto";
            dhcp-hostname = cfg.hostName;
            dhcp-send-hostname = 1;
          };
          ipv6.method = "disabled";
        };
      };
    };
    services.resolved.settings.Resolve.LLMNR = false;

    sops.secrets = genAttrs [
      "wifi/${cfg.user}/zhaw/identity"
      "wifi/${cfg.user}/zhaw/password"
    ] (_: {sopsFile = ../../home + "/${cfg.user}/secrets.yaml";});
    sops.templates."zhaw-wifi.env".content = ''
      ZHAW_IDENTITY=${config.sops.placeholder."wifi/${cfg.user}/zhaw/identity"}
      ZHAW_PASSWORD=${config.sops.placeholder."wifi/${cfg.user}/zhaw/password"}
    '';

    nixpkgs.overlays = [
      (_: prev: {
        networkmanager-openconnect = prev.networkmanager-openconnect.overrideAttrs (old: {
          postPatch =
            (old.postPatch or "")
            + ''
              substituteInPlace src/nm-openconnect-service.c --replace-fail \
                '(gpointer) "--syslog");' \
                '(gpointer) "--syslog"); g_ptr_array_add (openconnect_argv, (gpointer) "--local-hostname=${cfg.hostName}");'
            '';
        });
      })
    ];
    environment.shellAliases.zhaw-vpn =
      mkForce "openconnect-sso --server ras.zhaw.ch -- --local-hostname=${cfg.hostName}";
  };
}
