{
  config,
  lib,
  ...
}: {
  sops-host.keys = ["harmonia/secret-key"];

  services.harmonia = {
    cache = {
      enable = true;
      signKeyPaths = [config.sops.secrets."harmonia/secret-key".path];
      settings.bind = "127.0.0.1:5000";
    };
    gc = {
      enable = true;
      automatic = true;
      deleteOlderThan = "5d";
      keepRecent = "30d";
      ensureFree = "50G";
    };
  };
  nix.gc.automatic = lib.mkForce false;

  nix.sshServe = {
    enable = true;
    protocol = "ssh-ng";
    write = true;
    trusted = true;
    keys = [
      "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIFlxzsHYysZ5XedBkuSK1LOvWDbv9x2R1M0N26qn+i2z harmonia-upload"
    ];
  };
}
