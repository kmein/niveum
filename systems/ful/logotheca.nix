{ pkgs, ... }:
{
  services.nginx = {
    enable = true;
    additionalModules = [ pkgs.nginxModules.njs ];
    # quotes.json takes too long to parse per request; the quotes alone are about 5 MB
    appendHttpConfig = ''
      js_shared_dict_zone zone=logotheca:32m;
    '';
    virtualHosts."logotheca.${pkgs.lib.niveum.domain}" = {
      forceSSL = true;
      enableACME = true;
      root = "/var/www/logotheca";
      locations."= /random.json".extraConfig = ''
        js_import quote from ${./logotheca.js};
        js_content quote.random;
      '';
    };
  };
}
