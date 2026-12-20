{
  description = "niveum: packages, modules, systems";

  inputs = {
    agenix.url = "github:ryantm/agenix";
    epub-digest.url = "git+https://code.kmein.de/epub-digest";
    home-manager.url = "github:nix-community/home-manager/release-26.11";
    hyprspace.url = "github:hyprspace/hyprspace";
    hyprspace.inputs.nixpkgs.follows = "nixpkgs";
    hyprspace.inputs.flake-parts.follows = "flake-parts";
    nix-index-database.url = "github:nix-community/nix-index-database";
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.11";
    nixpkgs-unstable.url = "github:NixOS/nixpkgs/nixos-unstable";
    niphas.url = "git+https://code.kmein.de/niphas";
    panoptikon.url = "git+https://code.kmein.de/panoptikon";
    sgraebbel.url = "git+https://code.kmein.de/sgraebbel";
    nixos-hardware.url = "github:NixOS/nixos-hardware";
    kartei.url = "github:krebs/kartei";
    scripts.url = "git+https://code.kmein.de/to-hen";
    # Not a flake input proper: the overlay is imported directly so these
    # packages build against niveum's nixpkgs rather than syrinx's pin.
    sis.url = "git+https://code.kmein.de/sis?ref=refs/tags/v1.0.1";
    nsl.url = "github:kmein/nsl";
    syrinx.url = "git+https://code.kmein.de/syrinx";
    syrinx.flake = false;
    sneakernet-nix.url = "git+https://code.kmein.de/sneakernet-nix";
    stylix.url = "github:danth/stylix/release-26.11";
    tinc-graph.url = "github:kmein/tinc-graph";
    treefmt-nix.url = "github:numtide/treefmt-nix";
    wetter.url = "github:kmein/wetter";
    wrappers.url = "github:lassulus/wrappers";
    # no `follows` overrides: keep the upstream lock so the store paths
    # match numtide's binary cache
    llm-agents.url = "github:numtide/llm-agents.nix";
    sbox.url = "github:DavHau/sbox";
    sbox.flake = false;
    # only overlays/security is used: cve patches for nixpkgs packages
    superconfig.url = "github:lassulus/superconfig";
    superconfig.flake = false;

    agenix.inputs.nixpkgs.follows = "nixpkgs";
    epub-digest.inputs.nixpkgs.follows = "nixpkgs";
    nixos-hardware.inputs.nixpkgs.follows = "nixpkgs";
    sgraebbel.inputs.nixpkgs.follows = "nixpkgs-unstable";
    sneakernet-nix.inputs.nixpkgs.follows = "nixpkgs";
    home-manager.inputs.nixpkgs.follows = "nixpkgs";
    panoptikon.inputs.nixpkgs.follows = "nixpkgs";
    treefmt-nix.inputs.nixpkgs.follows = "nixpkgs";
    niphas.inputs.nixpkgs.follows = "nixpkgs-unstable";
    niphas.inputs.treefmt-nix.follows = "treefmt-nix";
    niphas.inputs.wrappers.follows = "wrappers";
    kartei.inputs.nixpkgs.follows = "nixpkgs";
    kartei.inputs.treefmt-nix.follows = "treefmt-nix";
    nix-index-database.inputs.nixpkgs.follows = "nixpkgs";
    scripts.inputs.nixpkgs.follows = "nixpkgs";
    sis.inputs.nixpkgs.follows = "nixpkgs";
    nsl.inputs.nixpkgs.follows = "nixpkgs";
    stylix.inputs.nixpkgs.follows = "nixpkgs";
    stylix.inputs.flake-parts.follows = "flake-parts";
    tinc-graph.inputs.nixpkgs.follows = "nixpkgs";
    wetter.inputs.nixpkgs.follows = "nixpkgs";
    wrappers.inputs.nixpkgs.follows = "nixpkgs";
    flake-parts.url = "github:hercules-ci/flake-parts";

    # "" points an input at this flake: nothing we use of these reads it
    kartei.inputs.fenix.follows = "";
    stylix.inputs.nur.follows = "";
  };

  outputs =
    {
      self,
      nixpkgs,
      hyprspace,
      home-manager,
      agenix,
      kartei,
      scripts,
      tinc-graph,
      llm-agents,
      nixpkgs-unstable,
      nixos-hardware,
      niphas,
      treefmt-nix,
      sis,
      syrinx,
      panoptikon,
      sgraebbel,
      nix-index-database,
      stylix,
      wetter,
      nsl,
      wrappers,
      sbox,
      superconfig,
      epub-digest,
      ...
    }:
    let
      lib = nixpkgs.lib;
      eachSupportedSystem = lib.genAttrs lib.systems.flakeExposed;
      treefmtEval = eachSupportedSystem (
        system:
        treefmt-nix.lib.evalModule nixpkgs.legacyPackages.${system} (
          { pkgs, ... }:
          {
            projectRootFile = "flake.nix";
            programs.nixfmt.enable = true;
            programs.ormolu.enable = true;
            programs.black.enable = true;
            programs.prettier.enable = true;
            programs.stylua.enable = true;
            # only dead let bindings: a closed pattern ({ lib, pkgs }:) called with fixed
            # arguments breaks when deadnix drops a name
            programs.deadnix = {
              enable = true;
              no-lambda-arg = true;
              no-lambda-pattern-names = true;
            };
            # deadnix first, so nixfmt formats what it leaves behind
            settings.formatter.deadnix.priority = 1;
            settings.formatter.nixfmt.priority = 2;
            programs.actionlint.enable = true;
          }
        )
      );
    in
    {

      apps = eachSupportedSystem (
        localSystem:
        let
          pkgs = import nixpkgs {
            system = localSystem;
            overlays = [ self.overlays.default ];
          };
          machines = import lib/machines.nix;
        in
        lib.mergeAttrsList [
          {
            mock-secrets = {
              type = "app";
              program = toString (
                pkgs.writers.writeDash "mock-secrets" ''
                  ${pkgs.findutils}/bin/find secrets -not -path '*/.*' -type f  | ${pkgs.coreutils}/bin/sort > secrets.txt
                ''
              );
            };
            # matches by name and version, so already patched CVEs show up too;
            # scans the runtime closure, so the system is built (or substituted) first
            vulnix = {
              type = "app";
              program = toString (
                pkgs.writers.writeDash "vulnix" ''
                  host=''${1:?usage: nix run .#vulnix -- <host> [vulnix args]}
                  shift
                  out=$(nix build --no-link --print-out-paths ".?submodules=1#nixosConfigurations.$host.config.system.build.toplevel") || exit 1
                  exec ${lib.getExe pkgs.vulnix} --closure --whitelist ${./vulnix-whitelist.toml} "$@" "$out"
                ''
              );
            };
          }
          (builtins.listToAttrs (
            map (
              hostname:
              let
                deployScript = pkgs.writers.writeBash "deploy-${hostname}" ''
                  reachable=$(${pkgs.try-connect.${hostname}}/bin/try-connect)

                  if [ -z "$reachable" ]; then
                    exit 1
                  fi

                  target="root@$reachable"
                  echo "Deploying to ${hostname} via $target"

                  sshopts=(-p ${toString machines.${hostname}.sshPort})
                  if [[ "$reachable" == *.onion ]]; then
                    # why? ControlPath=none
                    # SSH is trying to create a control socket with a path that includes
                    # the full .onion hostname, and Unix domain sockets have a path length
                    # limit (typically 108 characters). The .onion address is too long.
                    sshopts+=(-o "ProxyCommand=${pkgs.netcat}/bin/nc -x localhost:9050 %h %p" -o ControlPath=none)
                  fi
                  export NIX_SSHOPTS="''${sshopts[*]@Q}"

                  # plain ssh takes no brackets around IPv6 literals
                  ssh_host=''${reachable#[}
                  ssh_host=''${ssh_host%]}

                  # build and copy to the target: the system path goes to stdout (fd 3,
                  # captured), the log through nom to the terminal
                  out=$({
                    ${lib.getExe pkgs.nixos-rebuild-ng} build \
                      --max-jobs 2 \
                      --log-format internal-json \
                      --flake .?submodules=1#${hostname} \
                      --accept-flake-config \
                      --use-substitutes \
                      --target-host "$target" \
                      ${lib.optionalString (localSystem != machines.${hostname}.system) ''--build-host "$target"''} \
                      2>&1 >&3 | ${pkgs.nix-output-monitor}/bin/nom --json >&2
                  } 3>&1)
                  case $out in
                    /nix/store/*) ;;
                    *) echo "deploy-${hostname}: the build printed no system path" >&2; exit 1 ;;
                  esac

                  # the rest runs on the target, with the new system's own nixos-rebuild:
                  # --store-path copies the closure from here, but a target that builds
                  # itself (--build-host) has it only there.
                  # --no-reexec: re-exec with --store-path falls back to <nixpkgs/nixos>
                  on_target() {
                    ${pkgs.openssh}/bin/ssh "''${sshopts[@]}" "root@$ssh_host" \
                      "$out/sw/bin/nixos-rebuild" --no-reexec --store-path "$out" "$@"
                  }

                  # what changes: closure diff, then the units switching would touch
                  # the diff arrives on stderr
                  on_target dry-activate --diff 2>&1 | ${lib.getExe pkgs.grade-closure-diff}
                  [ "''${PIPESTATUS[0]}" = 0 ] || exit 1

                  read -r -p "switch ${hostname} to $out? [y/N] " answer
                  [ "$answer" = y ] || { echo "deploy-${hostname}: not switched" >&2; exit 1; }

                  on_target switch
                '';
              in
              lib.attrsets.nameValuePair "deploy-${hostname}" {
                type = "app";
                program = toString deployScript;
              }
            ) (builtins.attrNames (lib.intersectAttrs machines self.nixosConfigurations))
          ))
          (lib.optionalAttrs (localSystem == "x86_64-linux") {
            mouneh-install = {
              type = "app";
              program = lib.getExe (
                import systems/mouneh/install.nix {
                  inherit pkgs;
                  system = self.nixosConfigurations.mouneh.config.system.build.toplevel;
                }
              );
            };
          })
        ]
      );

      # TODO overlay for packages

      nixosModules = {
        telegram-bot = import modules/telegram-bot.nix;
        mail = import modules/mail.nix {
          wrapperModules = wrappers.wrapperModules // self.wrapperModules;
        };
        focus = import modules/focus.nix;
      };

      wrapperModules = import ./wrapperModules {
        inherit lib;
        wlib = wrappers.lib;
      };

      overlays.default = lib.composeManyExtensions [
        # first, so the overlays below build on the patched packages
        (import "${superconfig}/overlays/security")
        (import overlays/packages.nix)
        (import "${syrinx}/overlay.nix")
        (import overlays/unstable.nix { inherit nixpkgs-unstable; })
        (import overlays/wrappers.nix)
        (import overlays/inputs.nix {
          inherit
            llm-agents
            wetter
            agenix
            scripts
            tinc-graph
            sis
            sbox
            epub-digest
            ;
        })
        (import overlays/lib.nix)
      ];

      nixosConfigurations =
        let
          # on the hosts that install omp/claude-code, which numtide's cache serves
          numtideCache = {
            nix.settings.extra-substituters = [ "https://cache.numtide.com" ];
            nix.settings.extra-trusted-public-keys = [
              "niks3.numtide.com-1:DTx8wZduET09hRmMtKdQDxNNthLQETkc/yaX7M4qK0g="
            ];
          };
          profiles.base = [
            { nix.nixPath = [ "nixpkgs=${nixpkgs}" ]; }
            {
              # the flake's nixConfig only reaches local evaluations by trusted
              # users; hosts building themselves (ful via --build-host) and
              # untrusted users need the caches here
              nix.settings.extra-substituters = [ "https://kmein.cachix.org" ];
              nix.settings.extra-trusted-public-keys = [
                "kmein.cachix.org-1:rsJ2b6++VQHJ1W6rGuDUYsK/qUkFA3bNpO6PyEyJ9Ls="
              ];
              # dead caches and captive portals would otherwise stall every build
              # for curl's default of several minutes
              nix.settings.connect-timeout = 10;
            }
            {
              nixpkgs.overlays = [
                self.overlays.default
                panoptikon.overlays.default
              ];
            }
            # nixpkgs keeps the editor on for compatibility; it lets anyone at the
            # boot menu add init=/bin/sh
            { boot.loader.systemd-boot.editor = false; }
            # servers are entered as root over ssh; the desktops elevate with run0
            { security.sudo.enable = false; }
            niphas.nixosModules.nix
            configs/nix-gc.nix
            niphas.nixosModules.shell
            configs/spacetime.nix
            configs/tor.nix
            configs/systemd-tools.nix
          ];
          profiles.default = profiles.base ++ [
            agenix.nixosModules.default
            configs/sshd.nix
            hyprspace.nixosModules.default
            kartei.nixosModules.retiolum
            kartei.nixosModules.ca
            configs/retiolum.nix
            configs/hyprspace.nix
          ];
          profiles.desktop = [
            numtideCache
            niphas.nixosModules.editor
            niphas.nixosModules.git
            niphas.nixosModules.udiskie
            niphas.nixosModules.desktop
            nsl.nixosModules.default
            configs/niphas.nix
            home-manager.nixosModules.home-manager
            {
              # share the system pkgs (incl. overlays — otherwise HM evaluates
              # its own nixpkgs without them, yielding e.g. a stale niri) and
              # install user packages to /etc/profiles/per-user instead of
              # mutating ~/.nix-profile imperatively on activation
              home-manager.useGlobalPkgs = true;
              home-manager.useUserPackages = true;
            }
            nix-index-database.nixosModules.default
            stylix.nixosModules.stylix
          ];
          profiles.server = [
            # a failing mount would otherwise stop boot in emergency mode, without network
            # or sshd, on a machine without a screen
            { systemd.enableEmergencyMode = false; }
            configs/save-space.nix
            configs/prometheus-exporters.nix
          ];
        in
        {
          ful = nixpkgs.lib.nixosSystem {
            system = "aarch64-linux";
            specialArgs = { inherit self; };
            modules =
              profiles.default
              ++ profiles.server
              ++ [
                numtideCache
                systems/ful/configuration.nix
                panoptikon.nixosModules.default
                self.nixosModules.telegram-bot
                sgraebbel.nixosModules.default
              ];
          };
          makanek = nixpkgs.lib.nixosSystem {
            system = "x86_64-linux";
            specialArgs = { inherit self; };
            modules =
              profiles.default
              ++ profiles.server
              ++ [
                systems/makanek/configuration.nix
              ];
          };
          manakish = nixpkgs.lib.nixosSystem {
            system = "x86_64-linux";
            specialArgs = { inherit self; };
            modules =
              profiles.default
              ++ profiles.desktop
              ++ [
                systems/manakish/configuration.nix
                nixos-hardware.nixosModules.lenovo-thinkpad-x220
              ];
          };
          fatteh = nixpkgs.lib.nixosSystem {
            system = "x86_64-linux";
            specialArgs = { inherit self; };
            modules =
              profiles.default
              ++ profiles.desktop
              ++ [
                systems/fatteh/configuration.nix
                nixos-hardware.nixosModules.lenovo-thinkpad-t480
              ];
          };
          mouneh = nixpkgs.lib.nixosSystem {
            system = "x86_64-linux";
            specialArgs = { inherit self; };
            modules = profiles.base ++ profiles.desktop ++ [ systems/mouneh/configuration.nix ];
          };
        };

      formatter = eachSupportedSystem (system: treefmtEval.${system}.config.build.wrapper);
      checks = eachSupportedSystem (
        system:
        {
          formatting = treefmtEval.${system}.config.build.check self;
        }
        //
          lib.optionalAttrs
            (lib.elem system [
              "x86_64-linux"
              "aarch64-linux"
            ])
            {
              mail = import tests/mail.nix {
                inherit self;
                pkgs = nixpkgs.legacyPackages.${system};
              };
              passage = import tests/passage.nix {
                inherit self;
                pkgs = nixpkgs.legacyPackages.${system};
              };
              focus = import tests/focus.nix {
                inherit self;
                pkgs = nixpkgs.legacyPackages.${system};
              };
            }
      );

      packages = eachSupportedSystem (
        system:
        let
          pkgs = import nixpkgs {
            inherit system;
            config.allowUnfree = true;
            overlays = [ self.overlays.default ];
          };
          localNames = builtins.attrNames (import packages/default.nix pkgs);
        in
        lib.getAttrs localNames pkgs
        // {
          # the station catalogue, from syrinx
          streams = pkgs.radio-stations;
          # not in packages/: booksplit wraps a voidrice script,
          # timer is re-exported from nixpkgs
          inherit (pkgs) booksplit timer;
        }
      );
    };

  nixConfig = {
    extra-substituters = [
      "https://cache.numtide.com"
      "https://kmein.cachix.org"
    ];
    extra-trusted-public-keys = [
      "niks3.numtide.com-1:DTx8wZduET09hRmMtKdQDxNNthLQETkc/yaX7M4qK0g="
      "kmein.cachix.org-1:rsJ2b6++VQHJ1W6rGuDUYsK/qUkFA3bNpO6PyEyJ9Ls="
    ];
  };
}
