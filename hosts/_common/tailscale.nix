{config, ...}: let
  flags = ["--accept-routes"];
in {
  services.tailscale = {
    enable = true;
    useRoutingFeatures = "client";
    authKeyFile = config.sops.secrets."tailscale/authkey".path;
    extraUpFlags = ["--login-server=https://headscale.denzels.ch"] ++ flags;
    extraSetFlags = flags;
  };
  systemd.services.tailscaled-set.wantedBy = ["multi-user.target"];
  services.resolved.enable = true;
  sops-host.keys = ["tailscale/authkey"];
}
