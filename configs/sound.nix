{ pkgs, ... }:
{
  services.pipewire = {
    enable = true;
    alsa = {
      enable = true;
      support32Bit = true;
    };
    pulse.enable = true;
  };

  systemd.user.services.pipewire-pulse.path = [ pkgs.pulseaudio ];

  # llmnr lets anyone on the lan answer name lookups, to capture credentials
  services.resolved.settings.Resolve = {
    LLMNR = "no";
    MulticastDNS = "no";
  };

  # cast finds chromecasts by mdns; their answers go to udp 5353, which avahi used to open
  networking.firewall.interfaces.wlp3s0.allowedUDPPorts = [ 5353 ];

  environment.systemPackages = [
    pkgs.pavucontrol
    pkgs.pulseaudio # for pactl
  ];
}
