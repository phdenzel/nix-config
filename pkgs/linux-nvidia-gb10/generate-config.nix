# Exports the arm64-nvidia config from the source tree's own annotations and
# adapts it to NixOS. The result is committed as ./config.
{
  stdenv,
  python3,
  src,
  kernel,
}:
stdenv.mkDerivation {
  pname = "linux-nvidia-gb10-config";
  inherit (kernel) version;
  inherit src;

  dontUnpack = true;
  nativeBuildInputs = kernel.nativeBuildInputs ++ [python3];
  depsBuildBuild = kernel.depsBuildBuild;

  buildPhase = ''
    runHook preBuild
    mkdir build
    python3 $src/debian/scripts/misc/annotations \
      --file $src/debian.nvidia-7.0/config/annotations \
      --export --arch arm64 --flavour arm64-nvidia > build/.config

    bash $src/scripts/config --file build/.config \
      --set-str VERSION_SIGNATURE "" \
      --set-str SYSTEM_TRUSTED_KEYS "" \
      --set-str SYSTEM_REVOCATION_KEYS "" \
      --disable GCC_PLUGINS \
      --disable MODULE_SIG \
      --disable SECURITY_LOCKDOWN_LSM \
      --disable SECURITY_LOCKDOWN_LSM_EARLY \
      --disable UBSAN

    make -C $src O=$PWD/build ARCH=arm64 olddefconfig
    runHook postBuild
  '';

  installPhase = ''
    runHook preInstall
    install -m 644 build/.config $out
    runHook postInstall
  '';

  dontFixup = true;
}
