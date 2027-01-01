{
  lib,
  stdenv,
  fetchurl,
  dpkg,
  autoPatchelfHook,
  pam,
}:
stdenv.mkDerivation (finalAttrs: {
  pname = "dgx-dashboard";
  version = "0.39.3-5";

  src = fetchurl {
    url = "https://repo.download.nvidia.com/spark/ubuntu/arm64/pool/common/d/dgx-dashboard/dgx-dashboard_${finalAttrs.version}_arm64.deb";
    hash = "sha256-yxoC6nOGVRiHSoUqiw4ax6MNns6ztd7kMa8SxVmfXXM=";
  };

  nativeBuildInputs = [dpkg autoPatchelfHook];
  buildInputs = [pam];

  dontStrip = true;

  installPhase = ''
    runHook preInstall
    install -Dm555 opt/nvidia/dgx-dashboard/dashboard-admin -t $out/bin
    install -Dm555 opt/nvidia/dgx-dashboard-service/dashboard-service -t $out/bin
    install -Dm444 etc/dbus-1/system.d/com.nvidia.dgx.dashboard.admin1.conf -t $out/share/dbus-1/system.d
    runHook postInstall
  '';

  meta = {
    description = "Web dashboard for NVIDIA DGX Spark systems";
    homepage = "https://docs.nvidia.com/dgx/dgx-spark/dgx-dashboard.html";
    license = lib.licenses.unfree;
    sourceProvenance = [lib.sourceTypes.binaryNativeCode];
    platforms = ["aarch64-linux"];
    mainProgram = "dashboard-service";
  };
})
