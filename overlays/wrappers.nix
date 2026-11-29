# wrapped from upstream
final: prev:
let
  # someone else's dotfiles, run as us: bump by hand
  voidrice = prev.fetchFromGitHub {
    owner = "Lukesmithxyz";
    repo = "voidrice";
    rev = "b45fc5680674bba65e87123a3d95985766c86915";
    hash = "sha256-+WOmG2Rzlu1UXZVYe/y7y0/sBxUrZvy4deoGAr4+ttQ=";
  };
in
{
  wrapScript =
    {
      packages ? [ ],
      name,
      script,
    }:
    prev.writers.writeDashBin name ''PATH=$PATH:${
      prev.lib.makeBinPath (
        packages
        ++ [
          final.findutils
          final.coreutils
          final.gnused
          final.gnugrep
        ]
      )
    } ${script} "$@"'';
  tag = final.wrapScript {
    script = voidrice.outPath + "/.local/bin/tag";
    name = "tag";
    packages = [ final.ffmpeg ];
  };
  booksplit = final.wrapScript {
    script = voidrice.outPath + "/.local/bin/booksplit";
    name = "booksplit";
    packages = [
      final.ffmpeg
      final.glibc.bin
    ];
  };
  dmenu = prev.writers.writeDashBin "dmenu" ''exec ${final.rofi}/bin/rofi -dmenu "$@"'';
}
