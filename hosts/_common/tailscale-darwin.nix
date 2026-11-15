{
  config,
  lib,
  pkgs,
  ...
}: let
  tailscale = lib.getExe' config.services.tailscale.package "tailscale";
  flags = ["--accept-routes"];
  authKeyFile = config.sops.secrets."tailscale/authkey".path;
  autoconnect = pkgs.writeShellScript "tailscale-autoconnect" ''
    for _ in $(seq 60); do
      [ -s ${authKeyFile} ] \
        && state=$(${tailscale} status --json --peers=false 2>/dev/null | ${lib.getExe pkgs.jq} -r .BackendState) \
        && [ -n "$state" ] && [ "$state" != NoState ] \
        && break
      sleep 1
    done
    case "$state" in
      NeedsLogin|NeedsMachineAuth|Stopped)
        ${tailscale} up --auth-key "$(cat ${authKeyFile})" \
          ${lib.escapeShellArgs (["--login-server=https://headscale.denzels.ch"] ++ flags)}
        ;;
      *)
        ${tailscale} set ${lib.escapeShellArgs flags}
        ;;
    esac
  '';
in {
  services.tailscale.enable = true;

  launchd.daemons.tailscale-autoconnect.serviceConfig = {
    ProgramArguments = ["${autoconnect}"];
    RunAtLoad = true;
    StandardOutPath = "/var/log/tailscale-autoconnect.log";
    StandardErrorPath = "/var/log/tailscale-autoconnect.log";
  };

  sops-host.keys = ["tailscale/authkey"];
}
