{ config, lib, ... }:
let
  # specialisations have none themselves, so this holds only outside them
  isDefault = config.specialisation != { };
in
{
  # nvidia's driver cannot put pascal cards to sleep, so the mx150 would draw power all the
  # time; it runs only when booted into this specialisation
  specialisation.cuda.configuration.imports = [ ./cuda.nix ];

  # removing the device lets its pcie port suspend and cut its power
  services.udev.extraRules = lib.mkIf isDefault ''
    ACTION=="add", SUBSYSTEM=="pci", ATTR{vendor}=="0x10de", ATTR{class}=="0x03[0-9]*", ATTR{power/control}="auto", ATTR{remove}="1"
  '';
  # it would bind before the rule removes the device
  boot.blacklistedKernelModules = lib.mkIf isDefault [ "nouveau" ];
}
