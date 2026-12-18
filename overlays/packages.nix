# local packages; the flat name -> callPackage map lives in ../packages/default.nix
final: prev:
import ../packages prev
// {
  # github's .diff of the patch changed bytes; drop once nixpkgs has the new hash
  qt6Packages = prev.qt6Packages.overrideScope (
    _: qt6prev: {
      qtutilities = qt6prev.qtutilities.overrideAttrs (old: {
        patches = map (
          patch:
          if patch.name == "fix-quick-controls-style-module-name.patch" then
            prev.fetchpatch {
              inherit (patch) name;
              url = "https://github.com/Martchus/qtutilities/commit/4ab34adf6d8ab95cce2c49bf4ee3478eb9981fae.diff";
              hash = "sha256-Sk1ecwlQ69jtEO1rU3oUD9qK2YQ/rPCKzpUg7iROrsk=";
            }
          else
            patch
        ) old.patches;
      });
    }
  );
  vimPlugins = prev.vimPlugins // {
    icalendar-vim = prev.callPackage ../packages/vimPlugins/icalendar-vim.nix { }; # TODO upstream
    jq-vim = prev.callPackage ../packages/vimPlugins/jq-vim.nix { }; # TODO upstream
    typst-vim = prev.callPackage ../packages/vimPlugins/typst-vim.nix { }; # TODO upstream
    mdwa-nvim = prev.callPackage ../packages/vimPlugins/mdwa-nvim.nix { }; # TODO upstream
    vim-ernest = prev.callPackage ../packages/vimPlugins/vim-ernest.nix { }; # TODO upstream
    vim-256noir = prev.callPackage ../packages/vimPlugins/vim-256noir.nix { }; # TODO upstream
    vim-colors-paramount = prev.callPackage ../packages/vimPlugins/vim-colors-paramount.nix { }; # TODO upstream
    vim-fetch = prev.callPackage ../packages/vimPlugins/vim-fetch.nix { }; # TODO upstream
    vim-fsharp = prev.callPackage ../packages/vimPlugins/vim-fsharp.nix { }; # TODO upstream
    vim-mail = prev.callPackage ../packages/vimPlugins/vim-mail.nix { }; # TODO upstream
    vim-reason-plus = prev.callPackage ../packages/vimPlugins/vim-reason-plus.nix { }; # TODO upstream
  };
}
