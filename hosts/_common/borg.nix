{
  config,
  lib,
  pkgs,
  ...
}:
with lib; let
  hostName = config.networking.hostName;
  secret = name: "borg/${hostName}/${name}";
in {
  # Requires a repository for this host in ../_srv/borg.nix
  sops-host.keys = [(secret "ssh-key") (secret "passphrase")];

  programs.ssh.knownHosts."ygdrasil.home".publicKey = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAILpdW6yBAJDcIRy2iizvUridqtjnS57vFvaJGO3M1xp+";

  services.borgbackup.jobs.ygdrasil = {
    repo = "borg@ygdrasil.home:.";
    paths =
      ["/home" "/root" "/etc" "/var/lib"]
      ++ filter (path: hasAttr path config.fileSystems) ["/scratch" "/raid"];
    exclude = [
      "*/.Trash-*"
      "/home/*/.cache"
      "/home/*/.local/share/Trash"
      "/home/*/.local/share/containers"
      "/home/*/.local/share/Steam"
      "/home/*/.venvs"
      "/root/.cache"
      "/var/lib/containers"
      "/var/lib/ollama"
      "/var/lib/private/ollama"
      "/var/lib/systemd/coredump"
      "/var/lib/transmission"
    ];
    encryption = {
      mode = "repokey-blake2";
      passCommand = "cat ${config.sops.secrets.${secret "passphrase"}.path}";
    };
    environment.BORG_RSH = "ssh -i ${config.sops.secrets.${secret "ssh-key"}.path} -o BatchMode=yes -o ConnectTimeout=10";
    compression = "auto,zstd";
    extraCreateArgs = ["--stats" "--exclude-caches"];
    failOnWarnings = false;
    startAt = mkDefault "monthly";
    persistentTimer = true;
    inhibitsSleep = true;
    prune.keep = mkDefault {monthly = 12;};
  };

  systemd.services.borgbackup-job-ygdrasil = {
    after = [
      "suspend.target"
      "hibernate.target"
      "hybrid-sleep.target"
      "suspend-then-hibernate.target"
    ];
    serviceConfig = {
      ExecStartPre = "${pkgs.networkmanager}/bin/nm-online -q -t 60";
      Restart = "on-failure";
      RestartSec = "1h";
    };
  };
}
