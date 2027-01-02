{
  self,
  config,
  pkgs,
  lib,
  ...
}:
{
  # the X220's Sandy Bridge has no AVX2, and the default tincd, built for
  # x86-64-v3, dies with SIGILL. tincd-compat is upstream's baseline build
  services.tincr.package =
    lib.mkForce
      self.inputs.kartei.inputs.tincr.packages.${pkgs.stdenv.hostPlatform.system}.tincd-compat;

  # smapi exists only on older thinkpads, so these stay off the T480
  boot.extraModulePackages = with config.boot.kernelPackages; [
    tp_smapi
    acpi_call
  ];
  boot.kernelModules = [
    "tp_smapi"
    "acpi_call"
  ];

  # nothing uses the f5521gw wwan card, yet every resume re-enumerates it past powertop's
  # tuning, and it keeps its usb bus awake; a disabled port stays empty
  services.udev.extraRules = ''
    ACTION=="add", SUBSYSTEM=="usb", ENV{DEVTYPE}=="usb_device", ATTR{idVendor}=="0bdb", ATTR{idProduct}=="1911", ATTR{port/disable}="1"
  '';

  imports = [
    # Include the results of the hardware scan.
    ./hardware-configuration.nix
    ../../configs/default.nix
    ../../configs/battery.nix
    ../../configs/remote-builders.nix
    ../../configs/networkmanager.nix
    ../../configs/home-wifi.nix
  ];

  age.secrets = {
    syncthing-cert.file = ../../secrets/manakish-syncthing-cert.age;
    syncthing-key.file = ../../secrets/manakish-syncthing-key.age;
  };

  # Sandy Bridge (Gen6) HD Graphics 3000 has no hardware Vulkan driver
  # (anv is Gen9+, hasvk is Gen7-8), so wgpu falls back to software lavapipe,
  # which lacks SHADER_F16_IN_F32 and panics compiling iced_wgpu's f16 quad
  # shader (crashes ashell). Force wgpu onto the hardware GL backend (crocus),
  # where naga lowers the f16 packing to core unpackHalf2x16 and it just works.
  environment.sessionVariables.WGPU_BACKEND = "gl";

  networking = {
    useDHCP = false;
    interfaces = {
      enp0s25.useDHCP = true;
      wlp3s0.useDHCP = true;
      wwp0s20u4i6.useDHCP = true;
    };
    wireless.interfaces = [ "wlp3s0" ];
    retiolum = pkgs.lib.niveum.retiolumAddresses.manakish;
    hostName = "manakish";
  };

  system.stateVersion = "20.09"; # Did you read the comment?
}
