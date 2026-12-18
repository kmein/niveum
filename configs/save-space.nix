{
  documentation.doc.enable = false;
  documentation.enable = false;
  documentation.info.enable = false;
  documentation.man.enable = false;
  documentation.man.cache.enable = false;
  fonts.fontconfig.enable = false;
  # min-free (configs/nix-gc.nix) cannot free paths that old generations still
  # reference, so expire those here
  nix.gc.automatic = true;
  nix.gc.options = "--delete-older-than 14d";
  nix.optimise.automatic = true;
  services.journald.settings.Journal.SystemMaxUse = "500M";
}
