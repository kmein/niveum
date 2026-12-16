# niveum

> I must Create a System, or be enslav'd by another Man's. —William Blake

> [nĭvĕus](https://logeion.uchicago.edu/niveus), a, um, adj. [nix], _of_ or _from snow, snowy, snow-_ (poet.)
>
> 1. Lit.: aggeribus niveis informis, Verg. G. 3, 354: aqua, _cooled with snow_, Mart. 12, 17, 6; cf. id. 14, 104 and 117: mons, _covered with snow_, Cat. 64, 240.—
> 2. Transf., _snow-white, snowy_ (mostly poet.): a similitudine sic: Corpore niveum candorem, aspectu igneum ardorem assequebatur, Auct. Her. 4, 33, 44: lacerti, Verg. A. 8, 387: lac, id. E. 2, 20: hanc si capite niveae agnae exorari judicas, Sen. Q. N. 2, 36: Briseis niveo colore, Hor. C. 2, 4, 3: vestis, Ov. M. 10, 432: candidior nivei folio, Galatea, ligustri, id. ib. 13, 789: dens, id. H. 18, 18: quā notam duxit niveus videri, Hor. C. 4, 2, 59: panis, Juv. 5, 70: flumen, _clear, pellucid_, Sen. Hippol. 504: undae, Mart. 7, 32, 11: tribuni, _clothed in white togas_, Calp. Ecl. 7, 29; so, Quirites, Juv. 10, 45.

## Pressestimmen

> das ist ja pure poesie —[lennartmueh](https://github.com/lennartmueh/)

> Deine Configs sind wunderschön <3 —[flxai](https://github.com/flxai/)

## What this is

The configuration of kmein's own machines, published as a reference. A [Nix flake](https://nix.dev/manual/nix/stable/command-ref/new-cli/nix3-flake.html) defines each machine (a _host_): desktops, servers, family laptops and a bootable USB stick, `mouneh`. `systems/<host>/` holds each host; `configs/` holds the fragments they share.

- To reuse a part, look in `modules/` (NixOS modules with options), `packages/` and `wrapperModules/`.
- To deploy, you need Nix with flakes enabled and the private `secrets` submodule, which only the owner can fetch.
- Without the submodule, `mouneh` still evaluates, because it needs no secrets. Every other host needs it.

  ```sh
  nix eval --raw '.#nixosConfigurations.mouneh.config.system.build.toplevel.drvPath'
  ```

`nix flake show` lists what the flake builds. To list the hosts:

```sh
nix eval --json '.#nixosConfigurations' --apply builtins.attrNames
```

## Deploy a host

From the checkout root, run the deploy app of a host. Every host except `mouneh` has one, named after it:

```sh
nix run .#deploy-<host>
```

The app:

1. Probes the host's direct addresses in parallel and takes the first to answer: internal IP, external IP, [hyprspace](https://github.com/hyprspace/hyprspace) (the owner's peer-to-peer VPN) and [retiolum](https://github.com/krebs/retiolum) (a tinc VPN). If none answers and a Tor SOCKS proxy runs on `localhost:9050`, it falls back to the host's `.onion` address (its Tor hidden service).
2. Builds the system and copies it to the host, logging in as `root` over the SSH port from `lib/machines.nix`. If the host's architecture differs from yours (`ful` is aarch64), it builds on the host instead.
3. Shows what a switch would change: the diff between the running and the new system's package sets (their closures), and the units it would restart.
4. Asks `[y/N]`. Any answer but `y` stops without switching.

To switch the machine you are sitting at instead, run this from the checkout:

```sh
sudo nixos-rebuild switch --flake '.?submodules=1#<host>'
```

`mouneh` has no deploy app, because it is not in `lib/machines.nix`. It updates itself:

```sh
sudo nixos-rebuild switch --flake github:kmein/niveum#mouneh
```

To build or refresh a `mouneh` stick, run `nix run .#mouneh-install -- /dev/sdX` on x86_64 Linux. It partitions and encrypts a fresh stick, or adds a generation to an existing one.

## Check that a host evaluates

Evaluation catches most mistakes without building anything:

```sh
nix eval --raw '.?submodules=1#nixosConfigurations.<host>.config.system.build.toplevel.drvPath'
```

Success prints a `.drv` path. Always pass `?submodules=1`, because the `secrets` submodule has to be checked out. If you added files, `git add` them first, or the flake won't see them. After you add or remove a secret, refresh the manifest with `nix run .#mock-secrets`.

## Change DNS records

`dnsconfig.js` defines all zones. [dnscontrol](https://dnscontrol.org) applies them at hosting.de, using the API token that `creds.json` reads from `$HOSTINGDE_TOKEN`. The token is stored in [passage](https://github.com/FiloSottile/passage), a password manager built on age, as `api-keys/hosting.de`.

1. Validate the file. This needs neither network nor token:

   ```sh
   nix shell nixpkgs#dnscontrol --command dnscontrol check
   ```

2. Preview the changes against the live zones, then apply them. Read the preview first: `push` applies without asking.

   ```sh
   export HOSTINGDE_TOKEN=$(passage show api-keys/hosting.de)
   nix shell nixpkgs#dnscontrol --command dnscontrol preview
   nix shell nixpkgs#dnscontrol --command dnscontrol push
   ```

For editor completion, `dnscontrol write-types` generates `types-dnscontrol.d.ts`.

## Make an epub of a host's man pages

[man-epub](https://code.kmein.de/man-epub/) turns a host's man pages into one epub for an e-reader. It needs the `secrets` submodule, because it evaluates the host. `--impure` lets `builtins.getFlake` fetch flakes that are not pinned to a revision. From the checkout, for `fatteh`:

```sh
nix build --impure -o fatteh-man-pages.epub --expr '
  let
    man-epub = builtins.getFlake "git+https://code.kmein.de/man-epub";
    host = (builtins.getFlake "git+file://'"$PWD"'?submodules=1").nixosConfigurations.fatteh;
  in man-epub.lib.x86_64-linux.mkManEpub host.config.system.path'
```

The epub covers the packages the checkout configures, not what the host currently runs.

The result is a symlink into the Nix store, so copy it to the reader with `cp -L`.

## Procedures done by hand

- Adding a host: [docs/new-machine.md](docs/new-machine.md)
- Retiring a host: [docs/retire-machine.md](docs/retire-machine.md)
- Losing everything at home: [docs/disaster-recovery.md](docs/disaster-recovery.md)

## To do

🦗
