{
  config,
  lib,
  pkgs,
  ...
}: let
  tailscale = lib.getExe config.services.tailscale.package;
  authKeyFile = config.sops.secrets."tailscale/authkey".path;
  setFlags = ["--accept-routes" "--operator=phdenzel"];
  upFlags = ["--login-server=https://headscale.denzels.ch"] ++ setFlags;
  vpn-home = pkgs.writeShellScriptBin "vpn-home" ''
    case "''${1:-status}" in
      on) exec ${tailscale} up ${lib.escapeShellArgs upFlags} ;;
      off) exec ${tailscale} down ;;
      status) exec ${tailscale} status ;;
      *) echo "usage: vpn-home [on|off|status]" >&2; exit 1 ;;
    esac
  '';
in {
  services.tailscale = {
    enable = true;
    useRoutingFeatures = "client";
    extraSetFlags = setFlags;
  };

  systemd.services.tailscale-default-off = {
    description = "Register with headscale once and keep tailscale down at boot";
    after = ["tailscaled.service"];
    requires = ["tailscaled.service"];
    wantedBy = ["multi-user.target"];
    restartIfChanged = false;
    path = [config.services.tailscale.package pkgs.jq];
    serviceConfig = {
      Type = "oneshot";
      TimeoutStartSec = "60s";
    };
    script = ''
      until state=$(tailscale status --json --peers=false | jq -r .BackendState) \
        && [ -n "$state" ] && [ "$state" != NoState ]; do
        sleep 1
      done
      if [ "$state" = NeedsLogin ]; then
        tailscale up --auth-key "$(cat ${authKeyFile})" ${lib.escapeShellArgs upFlags}
      fi
      tailscale down
    '';
  };
  systemd.services.tailscaled-set = {
    after = ["tailscale-default-off.service"];
    wantedBy = ["multi-user.target"];
  };

  services.resolved.enable = true;
  environment.systemPackages = [vpn-home];
  sops-host.keys = ["tailscale/authkey"];
}
