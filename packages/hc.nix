{
  fetchgit,
  lib,
  makeWrapper,
  stdenv,
  coreutils,
  findutils,
  gawk,
  gnugrep,
  qrencode,
  texliveBasic,
  util-linux,
  zbar,
}:
stdenv.mkDerivation (finalAttrs: {
  name = "hc-${finalAttrs.version}";
  version = "1.0.0";

  src = fetchgit {
    url = "https://cgit.krebsco.de/hc";
    rev = "refs/tags/v${finalAttrs.version}";
    sha256 = "09349gja22p0j3xs082kp0fnaaada14bafszn4r3q7rg1id2slfb";
  };

  nativeBuildInputs = [ makeWrapper ];

  dontBuild = true;

  installPhase = ''
    runHook preInstall
    mkdir -p $out/bin

    cp $src/bin/hc $out/bin/hc

    wrapProgram $out/bin/hc \
      --prefix PATH : ${
        lib.makeBinPath [
          coreutils
          findutils
          gawk
          gnugrep
          qrencode
          # hc's document uses scrartcl, scrlayer-scrpage and lastpage
          (texliveBasic.withPackages (ps: [
            ps.koma-script
            ps.lastpage
          ]))
          util-linux
          zbar
        ]
      }
    runHook postInstall
  '';

  meta = {
    version = finalAttrs.version;
  };
})
