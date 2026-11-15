{
  lib,
  pkgs,
  ...
}: let
  controlUrl = "https://headscale.denzels.ch";
  tailscale = "/Applications/Tailscale.app/Contents/MacOS/Tailscale";
  upFlags = ["--login-server=${controlUrl}" "--accept-routes"];
  waitForApp = ''
    for _ in $(seq 60); do
      ${tailscale} status --json >/dev/null 2>&1 && break
      sleep 1
    done
  '';
  defaultOff = pkgs.writeShellScript "tailscale-default-off" ''
    ${waitForApp}
    ${tailscale} down
  '';
  vpn-home = pkgs.writeShellScriptBin "vpn-home" ''
    case "''${1:-status}" in
      on)
        open -ga Tailscale
        ${waitForApp}
        exec ${tailscale} up ${lib.escapeShellArgs upFlags}
        ;;
      off) exec ${tailscale} down ;;
      status) exec ${tailscale} status ;;
      *) echo "usage: vpn-home [on|off|status]" >&2; exit 1 ;;
    esac
  '';
in {
  homebrew.casks = ["tailscale-app"];

  system.defaults.CustomUserPreferences."io.tailscale.ipn.macsys".ControlURL = controlUrl;

  launchd.user.agents.tailscale-default-off.serviceConfig = {
    ProgramArguments = ["${defaultOff}"];
    RunAtLoad = true;
  };

  environment.systemPackages = [vpn-home];
}
