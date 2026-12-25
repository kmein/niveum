{ pkgs, ... }:
{
  services.nginx = {
    additionalModules = [ pkgs.nginxModules.njs ];
    # njs' own engine is deprecated since njs 1.0
    appendHttpConfig = ''
      js_engine qjs;
    '';
  };
}
