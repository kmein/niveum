{ config, lib, ... }:
let
  # the boot menu is the rollback set; older generations would only pin their
  # closures against the collection below
  prune =
    limit:
    lib.optionalString (limit != null) ''
      ${lib.getExe' config.nix.package "nix-env"} --profile /nix/var/nix/profiles/system --delete-generations +${toString limit}
    '';
in
{
  # collect when the store runs short instead of on a timer, so a laptop offline
  # still finds the build inputs a nightly gc would have deleted
  nix.settings = {
    min-free = 1024 * 1024 * 1024;
    max-free = 3 * 1024 * 1024 * 1024;
  };

  boot.loader.systemd-boot.extraInstallCommands = prune config.boot.loader.systemd-boot.configurationLimit;
  boot.loader.grub.extraInstallCommands = prune config.boot.loader.grub.configurationLimit;
}
