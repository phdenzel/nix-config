{
  lib,
  stdenv,
  fetchurl,
  dpkg,
  autoPatchelfHook,
  makeWrapper,
  wrapGAppsHook3,
  alsa-lib,
  at-spi2-core,
  cups,
  gtk3,
  libGL,
  libgbm,
  libnotify,
  libsecret,
  libxkbcommon,
  libxscrnsaver,
  libxtst,
  nspr,
  nss,
  openssh,
  systemdLibs,
  xdg-utils,
}: let
  sources = {
    aarch64-linux = {
      arch = "arm64";
      hash = "sha256-y0klMw2Eq9+M6C8g496FAUQbh8p0zk6M7LpShUE/sgQ=";
    };
    x86_64-linux = {
      arch = "amd64";
      hash = "sha256-3A75cAEtDc4zTcT2Fk1My8oWlUDz8ZySW7aG47smxNU=";
    };
  };
  source =
    sources.${stdenv.hostPlatform.system}
    or (throw "nvidia-sync is not available for ${stdenv.hostPlatform.system}");
in
  stdenv.mkDerivation (finalAttrs: {
    pname = "nvidia-sync";
    version = "0.162.0-9";

    src = fetchurl {
      url = "https://workbench.download.nvidia.com/stable/linux/debian/pool/proprietary/n/nvidia-sync/nvidia-sync_${finalAttrs.version}_${source.arch}.deb";
      inherit (source) hash;
    };

    nativeBuildInputs = [dpkg autoPatchelfHook makeWrapper wrapGAppsHook3];
    buildInputs = [
      alsa-lib
      at-spi2-core
      cups
      gtk3
      libgbm
      libsecret
      libxkbcommon
      libxscrnsaver
      libxtst
      nspr
      nss
    ];
    runtimeDependencies = [libGL libnotify libsecret systemdLibs];

    dontStrip = true;
    dontWrapGApps = true;

    installPhase = ''
      runHook preInstall
      mkdir -p $out/opt $out/share
      cp -r "opt/NVIDIA Sync" $out/opt/nvidia-sync
      cp -r usr/share/icons usr/share/applications $out/share/
      rm $out/opt/nvidia-sync/chrome-sandbox
      substituteInPlace $out/share/applications/nvidia-sync.desktop \
        --replace-fail '"/opt/NVIDIA Sync/nvidia-sync"' nvidia-sync
      runHook postInstall
    '';

    preFixup = ''
      makeWrapper $out/opt/nvidia-sync/nvidia-sync.bin $out/bin/nvidia-sync \
        "''${gappsWrapperArgs[@]}" \
        --prefix PATH : ${lib.makeBinPath [openssh xdg-utils]} \
        --prefix LD_LIBRARY_PATH : ${lib.makeLibraryPath [libGL]} \
        --add-flags --ozone-platform=x11
    '';

    meta = {
      description = "SSH tunnelling client for NVIDIA DGX Spark and other remote systems";
      homepage = "https://docs.nvidia.com/sync/latest/";
      license = lib.licenses.unfree;
      sourceProvenance = [lib.sourceTypes.binaryNativeCode];
      platforms = lib.attrNames sources;
      mainProgram = "nvidia-sync";
    };
  })
