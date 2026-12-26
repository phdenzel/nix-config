{pkgs, ...}: {
  environment.systemPackages = with pkgs; [
    easytag
    exiftool
    flac2all
    stable.handbrake
    kdePackages.kdenlive
    makemkv  # broken links
    mkvtoolnix
  ];
}
