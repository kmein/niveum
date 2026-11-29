# niveum

> I must Create a System, or be enslav'd by another Man's. —William Blake

> [nĭvĕus](https://logeion.uchicago.edu/niveus), a, um, adj. [nix], _of_ or _from snow, snowy, snow-_ (poet.)
>
> 1. Lit.: aggeribus niveis informis, Verg. G. 3, 354: aqua, _cooled with snow_, Mart. 12, 17, 6; cf. id. 14, 104 and 117: mons, _covered with snow_, Cat. 64, 240.—
> 2. Transf., _snow-white, snowy_ (mostly poet.): a similitudine sic: Corpore niveum candorem, aspectu igneum ardorem assequebatur, Auct. Her. 4, 33, 44: lacerti, Verg. A. 8, 387: lac, id. E. 2, 20: hanc si capite niveae agnae exorari judicas, Sen. Q. N. 2, 36: Briseis niveo colore, Hor. C. 2, 4, 3: vestis, Ov. M. 10, 432: candidior nivei folio, Galatea, ligustri, id. ib. 13, 789: dens, id. H. 18, 18: quā notam duxit niveus videri, Hor. C. 4, 2, 59: panis, Juv. 5, 70: flumen, _clear, pellucid_, Sen. Hippol. 504: undae, Mart. 7, 32, 11: tribuni, _clothed in white togas_, Calp. Ecl. 7, 29; so, Quirites, Juv. 10, 45.

## Pressestimmen

> das ist ja pure poesie —[riotbib](https://github.com/riotbib/)

> Deine Configs sind wunderschön <3 —[flxai](https://github.com/flxai/)

## Deployment

### Hosts

Every entry in `nixosConfigurations` has a matching app:

```sh
nix run .#deploy-ful
```

It probes the machine's direct addresses (internal IP, external IP, hyprspace, retiolum) in parallel and takes the first to answer, falling back to the `.onion` via Tor; then it runs `nixos-rebuild switch --flake .?submodules=1#<host> --target-host root@…` on the SSH port from `lib/machines.nix`. When the host's architecture differs from the local one — `ful` is aarch64 — it builds on the target as well.

Check a host evaluates before deploying:

```sh
nix eval --raw '.?submodules=1#nixosConfigurations.ful.config.system.build.toplevel.drvPath'
```

`?submodules=1` is not optional: the `secrets` submodule has to be checked out, and new files must be `git add`ed or the flake won't see them. After adding or removing a secret, refresh the manifest with `nix run .#mock-secrets`.

Adding a host: [docs/new-machine.md](docs/new-machine.md). Retiring one: [docs/retire-machine.md](docs/retire-machine.md). Losing everything at home: [docs/disaster-recovery.md](docs/disaster-recovery.md).

### DNS

All zones live in `dnsconfig.js` and are managed with [dnscontrol](https://dnscontrol.org) at hosting.de:

```sh
nix shell nixpkgs#dnscontrol --command dnscontrol check    # validate, no network
HOSTINGDE_TOKEN=$(passage show api-keys/hosting.de) nix shell nixpkgs#dnscontrol --command dnscontrol preview  # diff against the live zones
HOSTINGDE_TOKEN=$(passage show api-keys/hosting.de) nix shell nixpkgs#dnscontrol --command dnscontrol push     # apply
```

`creds.json` takes the hosting.de API token from `$HOSTINGDE_TOKEN`; it lives in passage as `api-keys/hosting.de`, outside every checkout an agent can read. `dnscontrol write-types` regenerates `types-dnscontrol.d.ts` for editor completion.

## Man pages as an epub

[man-epub](https://code.kmein.de/man-epub/) turns a host's man pages into one epub for the e-reader. From the checkout, for fatteh:

```sh
nix build --impure -o fatteh-man-pages.epub --expr '
  let
    man-epub = builtins.getFlake "git+https://code.kmein.de/man-epub";
    host = (builtins.getFlake "git+file://'"$PWD"'?submodules=1").nixosConfigurations.fatteh;
  in man-epub.lib.x86_64-linux.mkManEpub host.config.system.path'
```

It covers the packages the checkout configures, not what the host currently runs. The result is a symlink into the store, so copy it to the reader with `cp -L`.

## To do

🦗
