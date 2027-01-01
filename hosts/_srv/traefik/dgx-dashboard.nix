{config, ...}: let
  rule = "Host(`dgx-dashboard.home`)";
in {
  services.traefik.dynamicConfigOptions.http = {
    routers.dgx-dashboard = {
      inherit rule;
      service = "dgx-dashboard";
      entryPoints = ["websecure"];
      tls = {};
    };
    routers.dgx-dashboard-redirect = {
      inherit rule;
      service = "dgx-dashboard";
      entryPoints = ["web"];
      middlewares = ["dgx-dashboard-https"];
    };
    middlewares.dgx-dashboard-https.redirectScheme = {
      scheme = "https";
      permanent = true;
    };
    services.dgx-dashboard.loadBalancer.servers = [
      {
        url = "http://127.0.0.1:${toString config.services.dgx-dashboard.port}";
      }
    ];
  };
}
