{ pkgs, ... }:
{
  services.pipewire = {
    enable = true;
    alsa = {
      enable = true;
      support32Bit = true;
    };
    pulse.enable = true;
    jack.enable = true;
  };

  systemd.user.services.pipewire-pulse.path = [ pkgs.pulseaudio ];

  services.avahi = {
    enable = true;
    publish.enable = true;
    publish.userServices = true;
  };

  # llmnr lets anyone on the lan answer name lookups, to capture credentials
  services.resolved.settings.Resolve = {
    LLMNR = "no";
    MulticastDNS = "no"; # avahi does mdns
  };

  environment.systemPackages = [
    pkgs.pavucontrol
    pkgs.pulseaudio # for pactl
  ];
}
