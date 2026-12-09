{
  config,
  pkgs,
  ...
}: {
  programs.password-store = {
    enable = true;
    package = pkgs.pass.withExtensions (exts: [
      (
        if pkgs.stdenv.hostPlatform.isDarwin
        then
          # Darwin's regex engine drops the optional `([^:?]+)?` capture, losing issuer-less account names
          exts.pass-otp.overrideAttrs (old: {
            patchPhase =
              (old.patchPhase or "")
              + ''
                substituteInPlace otp.bash --replace-fail '(([^:?]+)?(:' '(([^:?]*)(:'
              '';
          })
        else exts.pass-otp
      )
    ]);
    settings = {
      PASSWORD_STORE_DIR = "${config.home.homeDirectory}/.password-store";
    };
  };
}
