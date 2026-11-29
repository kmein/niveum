{ pkgs, ... }:
{
  environment.systemPackages = [
    # pkgs.luanti # fka minetest
    # pkgs.openarena
    # pkgs.teeworlds
    # pkgs.freeciv
    # pkgs.lincity-ng
    # pkgs.superTuxKart
  ];
  networking.firewall = {
    # for 0ad multiplayer; 0ad itself is in the nix profile, as its data alone would fill the cachix cache
    allowedTCPPorts = [ 20595 ];
    allowedUDPPorts = [ 20595 ];
  };
}
