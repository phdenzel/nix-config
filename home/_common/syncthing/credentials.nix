{
  config,
  lib,
  ...
} @ args:
with lib; let
  cfg = config.syncthingCredentials;
  osConfig = args.osConfig or null;
  secret = name: "syncthing/${cfg.user}/${cfg.host}/${name}";
  secretPath = name:
    if osConfig != null
    then osConfig.sops.secrets.${secret name}.path
    else config.sops.secrets.${secret name}.path;
in {
  options.syncthingCredentials = {
    enable = mkEnableOption "Syncthing GUI credentials, key and cert from sops secrets";
    user = mkOption {
      description = "Username whose syncthing secrets are used.";
      type = types.str;
      default = "phdenzel";
    };
    host = mkOption {
      description = "Hostname whose syncthing secrets are used.";
      type = types.str;
    };
  };

  config = mkIf cfg.enable {
    sops-hm.secrets = optionals (osConfig == null) (map secret ["password" "key.pem" "cert.pem"]);
    services.syncthing = {
      guiCredentials = {
        username = "${cfg.user}";
        passwordFile = "${secretPath "password"}";
      };
      key = "${secretPath "key.pem"}";
      cert = "${secretPath "cert.pem"}";
    };
  };
}
