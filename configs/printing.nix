{ pkgs, lib, ... }:
let
  # the officejet needs no plugin (models.dat: plugin=0), and the plugin is unfree, so never cached
  hp-driver = pkgs.hplip;
in
{
  services.printing = {
    enable = true;
    drivers = [ hp-driver ];
    # the printers are declared below with fixed URIs, so there is nothing to
    # discover; cups-browsed only parses untrusted network announcements
    browsed.enable = false;
    # unix socket only: no tcp port, no web ui, nothing shared
    listenAddresses = [ "/run/cups/cups.sock" ];
    allowFrom = [ ];
    browsing = false;
    defaultShared = false;
    openFirewall = false;
    webInterface = false;
    startWhenNeeded = true;
  };

  systemd.services.cups.serviceConfig = {
    NoNewPrivileges = true;
    PrivateTmp = true;
    ProtectHome = true;
    ProtectKernelTunables = true;
    ProtectKernelModules = true;
    ProtectControlGroups = true;
    RestrictAddressFamilies = [ "AF_UNIX" "AF_INET" "AF_INET6" ];
    RestrictRealtime = true;
    LockPersonality = true;
  };

  hardware.sane = {
    enable = true;
    extraBackends = [ hp-driver ];
  };

  environment.systemPackages = [
    pkgs.system-config-printer
    pkgs.simple-scan
    hp-driver
  ];

  # users.users.me.extraGroups is set in configs/default.nix which defines the "me" user

  hardware.printers.ensurePrinters = [
    {
      name = "OfficeJet";
      location = "Zimmer";
      deviceUri = "https://${pkgs.lib.niveum.localAddresses.officejet}";
      model = "drv:///hp/hpcups.drv/hp-officejet_4650_series.ppd";
      ppdOptions = {
        Duplex = "DuplexNoTumble"; # DuplexNoTumble DuplexTumble None
        PageSize = "A4"; # A4 A4.FB A4.Duplex
        MediaType = "Plain";
        OutputMode = "Normal";
        ColorModel = "KGray"; # RGB CMYGray KGray
      };
    }
  ];
}
/*
  HP/hp-officejet_4650_series.ppd.gz
  drv:///hp/hpcups.drv/hp-officejet_4650_series.ppd
*/
