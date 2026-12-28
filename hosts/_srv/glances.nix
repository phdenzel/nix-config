{
  config,
  pkgs,
  ...
}: let
  configFile = (pkgs.formats.ini {}).generate "glances.conf" {
    outputs.webui_allowed_hosts = "localhost,127.0.0.1,glances.${config.networking.hostName}.home";
  };
in {
  services.glances = {
    enable = true;
    port = 61208;
    # openFirewall = true;
    extraArgs = [
      "--config"
      "${configFile}"
      "--meangpu"
      "--webserver"
    ];
  };
}
