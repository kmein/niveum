{
  config,
  lib,
  pkgs,
  ...
}:
{
  imports = [
    ./cuda.nix
    ../../configs/applicative.nix
    ./hardware-configuration.nix
    ../../configs/networkmanager.nix
    ../../configs/default.nix
    ../../configs/dictation.nix
    ../../configs/home-wifi.nix
    ../../configs/gaming.nix
    {
      nsl = {
        enable = true;
        machines.dungeon = {
          bindHome = false;
          privateUsers = true;
          distro = "debian";
          release = "trixie";
          user = "kfm";
        };
      };
    }
  ];

  hardware.facter.reportPath = ./facter.json;

  services.illum.enable = true;

  # for the hansemerkur app, which has no web portal
  virtualisation.waydroid.enable = true;
  # the default package wants iptables-legacy, whose ip_tables module the kernel no longer ships
  virtualisation.waydroid.package = pkgs.waydroid-nftables;

  # ELAN touchscreen is haunted; hidden from libinput so every compositor ignores it
  services.udev.extraRules = ''
    ACTION=="add|change", KERNEL=="event[0-9]*", ENV{ID_INPUT_TOUCHSCREEN}=="1", ENV{LIBINPUT_IGNORE_DEVICE}="1"
  '';

  boot.binfmt.emulatedSystems = [ "aarch64-linux" ];

  age.secrets = {
    syncthing-cert.file = ../../secrets/fatteh-syncthing-cert.age;
    syncthing-key.file = ../../secrets/fatteh-syncthing-key.age;
  };

  networking.hostName = "fatteh";
  networking.retiolum = pkgs.lib.niveum.retiolumAddresses.fatteh;

  system.stateVersion = "23.11";
}
