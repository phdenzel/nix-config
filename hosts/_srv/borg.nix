{lib, ...}:
with lib; let
  root = "/data/backups";
  hostKeys = {
    fenrix = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIE187FKkRdyR1ecg/rZ0khUb9dxXauSh9rhXScH8oEkU borg@fenrix";
  };
in {
  services.borgbackup.repos =
    mapAttrs (host: key: {
      path = "${root}/${host}";
      authorizedKeys = [key];
    })
    hostKeys;

  users.users.borg.extraGroups = ["media"];

  systemd.services =
    mapAttrs' (host: _:
      nameValuePair "borgbackup-repo-${host}" {
        unitConfig.RequiresMountsFor = [root];
        script = mkAfter "chmod 0700 ${root}/${host}";
      })
    hostKeys;
}
