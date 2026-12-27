# Upload every locally built store path to the harmonia cache on ygdrasil
{
  config,
  pkgs,
  ...
}: let
  uploadKey = config.sops.secrets."harmonia/upload-key".path;
  upload = pkgs.writeShellScript "harmonia-upload" ''
    set -f
    export IFS=' '
    export PATH=${pkgs.openssh}/bin:$PATH
    [ -n "$OUT_PATHS" ] || exit 0
    ${pkgs.coreutils}/bin/timeout 900 ${config.nix.package}/bin/nix copy --no-check-sigs --substitute-on-destination \
      --to "ssh-ng://nix-ssh@ygdrasil.home?ssh-key=${uploadKey}" \
      $OUT_PATHS || echo "harmonia-upload: failed to upload $OUT_PATHS" >&2
    exit 0
  '';
in {
  sops-host.keys = ["harmonia/upload-key"];

  nix.settings.post-build-hook = upload;

  programs.ssh.knownHosts."ygdrasil.home".publicKey = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAILpdW6yBAJDcIRy2iizvUridqtjnS57vFvaJGO3M1xp+";
}
