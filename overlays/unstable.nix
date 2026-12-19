# packages pulled from nixpkgs-unstable
{ nixpkgs-unstable }:
final: prev:
let
  unstablePkgs = import nixpkgs-unstable {
    inherit (prev.stdenv.hostPlatform) system;
    config = {
      allowUnfree = true;
      # zotero's gecko runtime, mozilla's binary of an eol esr; on stable it is compiled from source
      allowInsecurePredicate = pkg: prev.lib.getName pkg == "firefox-esr-140-bin-unwrapped";
    };
  };
in
{
  inherit (unstablePkgs)
    zotero
    ;
}
