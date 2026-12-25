{ pkgs, ... }:
{
  services.nginx = {
    enable = true;
    virtualHosts."logotheca.${pkgs.lib.niveum.domain}" = {
      forceSSL = true;
      enableACME = true;
      root = "/var/www/logotheca";
    };
  };
}
