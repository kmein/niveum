{
  lib,
  stdenv,
  fetchgit,
  makeWrapper,
  coreutils,
  gawk,
  gnused,
  netcat,
  nettools,
  openssl,
  unixtools,
}:
stdenv.mkDerivation (finalAttrs: {
  pname = "ircsink";
  version = "1.2.0";

  src = fetchgit {
    url = "https://cgit.krebsco.de/ircaids";
    rev = finalAttrs.version;
    hash = "sha256-D4+9xPA6x8RuNSsTOxxpL5Kv4lmU/wtwSjY7SkmxNBE=";
  };

  nativeBuildInputs = [ makeWrapper ];

  installPhase = ''
    runHook preInstall
    install -D -m755 bin/ircsink $out/bin/ircsink
    wrapProgram $out/bin/ircsink --prefix PATH : ${
      lib.makeBinPath [
        coreutils
        unixtools.getopt
        gawk
        gnused
        netcat
        openssl
        nettools
      ]
    }
    runHook postInstall
  '';

  meta = {
    description = "IRC notifications implemented as a shell script";
    license = lib.licenses.mit;
    mainProgram = "ircsink";
  };
})
