{
  services.nginx.virtualHosts."schilfpalast.de" = {
    forceSSL = true;
    enableACME = true;
    serverAliases = [ "www.schilfpalast.de" ];
    root = "/var/www/schilfpalast.de";
  };
}
