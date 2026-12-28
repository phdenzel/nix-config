{inputs, pkgs, ...}: {
  environment.systemPackages = with pkgs; [
    openconnect
    inputs.openconnect-sso.packages.${stdenv.hostPlatform.system}.openconnect-sso
  ];

  environment.shellAliases.zhaw-vpn = "openconnect-sso --server ras.zhaw.ch";

  networking.networkmanager = {
    plugins = [pkgs.networkmanager-openconnect];
    ensureProfiles.profiles.ZHAW-VPN = {
      connection = {
        id = "ZHAW VPN";
        type = "vpn";
        autoconnect = false;
      };
      vpn = {
        service-type = "org.freedesktop.NetworkManager.openconnect";
        protocol = "anyconnect";
        gateway = "ras.zhaw.ch";
        useragent = "AnyConnect";
        authtype = "password";
        cookie-flags = 2;
        gateway-flags = 2;
        gwcert-flags = 2;
        resolve-flags = 2;
        # NetworkManager drops the whole login if any returned secret is unflagged
        lasthost-flags = 2;
        autoconnect-flags = 2;
        save_passwords-flags = 2;
        xmlconfig-flags = 2;
        certsigs-flags = 2;
      };
      ipv4.method = "auto";
      ipv6.method = "auto";
    };
  };
}
