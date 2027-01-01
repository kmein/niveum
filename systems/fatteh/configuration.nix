{
  config,
  lib,
  pkgs,
  ...
}:
{
  imports = [
    ./gpu.nix
    ../../configs/applicative.nix
    ../../configs/battery.nix
    ../../configs/remote-builders.nix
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

  services.udev.extraRules = ''
    # the elan touchscreen is haunted, and every resume resets it; a disabled port stays empty
    ACTION=="add", SUBSYSTEM=="usb", ENV{DEVTYPE}=="usb_device", ATTR{idVendor}=="04f3", ATTR{idProduct}=="2398", ATTR{port/disable}="1"

    # the xmm7360 lte modem never runtime-suspends and keeps the cpu out of deep package
    # c-states; removing it lets its pcie port suspend. README.md has how to use it
    ACTION=="add", SUBSYSTEM=="pci", ATTR{vendor}=="0x8086", ATTR{device}=="0x7360", ATTR{power/control}="auto", ATTR{remove}="1"

    # the i219 never answers its wakeup from ultra low power, so every suspend waited 2.5s
    # for networkmanager to take it down; awake, it measured no extra draw
    ACTION=="add", SUBSYSTEM=="pci", ATTR{vendor}=="0x8086", ATTR{device}=="0x15d7", ATTR{power/control}="on"

    # nothing uses the ir camera, yet every resume resets it; a disabled port stays empty
    ACTION=="add", SUBSYSTEM=="usb", ENV{DEVTYPE}=="usb_device", ATTR{idVendor}=="04f2", ATTR{idProduct}=="b613", ATTR{port/disable}="1"

    # resetting the webcam held up every resume by a second; without persist it is
    # re-enumerated after userspace thaws instead
    ACTION=="add", SUBSYSTEM=="usb", ENV{DEVTYPE}=="usb_device", ATTR{idVendor}=="04f2", ATTR{idProduct}=="b604", ATTR{power/persist}="0"
  '';
  # it would bind before the rule removes the device
  boot.blacklistedKernelModules = [ "iosm" ];

  boot.binfmt.emulatedSystems = [ "aarch64-linux" ];

  age.secrets = {
    syncthing-cert.file = ../../secrets/fatteh-syncthing-cert.age;
    syncthing-key.file = ../../secrets/fatteh-syncthing-key.age;
  };

  networking.hostName = "fatteh";
  networking.retiolum = pkgs.lib.niveum.retiolumAddresses.fatteh;

  system.stateVersion = "23.11";
}
