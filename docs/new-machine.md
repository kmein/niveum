# Adding a machine

Follow this when a new laptop or server joins the flake. It assumes you can already deploy the existing machines and decrypt `secrets/` with your own key or the paper key. [retire-machine.md](retire-machine.md) undoes it.

There are two kinds of machine:

- **Laptop**: `profiles.default ++ profiles.desktop` and `configs/default.nix`, like fatteh.
- **Server**: `profiles.default ++ profiles.server`, like makanek.

Terms used below:

- **agenix** encrypts the files in `secrets/` to ssh keys, and each host decrypts them with its host key on first boot.
- **retiolum** (names `*.r`) and **hyprspace** (names `*.h`) are the two overlay networks the machines use to reach each other. **kartei** is krebs' registry of retiolum hosts.
- **`<host>.niveum`** is the ssh alias that runs `try-connect`, which races every route to the host and falls back to Tor.

A machine's identity is its entry in `lib/machines.nix`. This repo derives ssh host key pinning, `try-connect`, the deploy apps, hyprspace peers and `*.h` names, `ownAddresses` (the addresses nginx treats as our own) and `hyprspaceOnly` (the nginx gate for private vhosts) from it. Places that list hosts by hand are under [Write the configuration](#write-the-configuration).

The order matters. Every key must exist, and every secret must be encrypted to the host, before the install, because agenix decrypts with the host key on first boot. The hyprspace addresses and the onion hostname exist only after that boot; those steps come last.

## Make the keys

Make the private keys in `/dev/shm`, where they never touch a disk. Keep this shell open until the last step: `$h` and `$k` are used all the way down. In a new shell, define them again.

```sh
h=<host>; k=/dev/shm/$h; mkdir -m 700 $k
```

1. **Host key.** Its public half goes into `hostKey` in `lib/machines.nix` and into `system.<host>` in `secrets/secrets.nix`.

   ```sh
   ssh-keygen -t ed25519 -N '' -C "root@$h" -f $k/ssh_host_ed25519_key
   ```

2. **Hyprspace key.** The command prints the peer id; put it in `hyprspace.id`.

   ```sh
   nix run github:hyprspace/hyprspace -- keygen --private-key-file $k/hyprspace
   ```

3. **Retiolum key.** This registers the host in kartei, a repository that is not part of this checkout:
   1. In a fork of [kartei](https://github.com/krebs/kartei), run `nix run .#add-host` with namespace `kmein`. Move the private key it reports to `$k/retiolum`. [retire-machine.md](retire-machine.md) mentions a `kmein/users/kmein-<host>` entry for laptops, which is how a laptop's user key reaches kartei. This checkout cannot tell whether `add-host` creates it, so run `git status` in the fork to see what it added.
   2. Add `<host>.r` to `kmein/hosts/<host>/retiolum/aliases`. Everything here reaches hosts by that name.
   3. Ask in #krebs on IRC for a free `10.243.x.y`. kartei treats IPv4 as optional, but this repo doesn't: `retiolumAddresses` in `lib/default.nix` reads both `retiolum.ipv4` and `retiolum.ipv6` of every host, so evaluation fails for a host that lacks either.
   4. Open a PR from the fork. Once it's merged, run `nix flake update kartei` here.

   Stockholm also refers to kartei hosts (`krebs/2configs/mud.nix`, `krebs/3modules/kartei/overlay.nix`, per retire-machine.md). Whether a new host needs an entry there is unverified here.

   If the host is an x86 CPU without AVX2, tincd dies there with SIGILL. Use `tincd-compat`, as manakish does (`systems/manakish/configuration.nix`).

## Encrypt the secrets

1. In `secrets/secrets.nix`, add `system.<host>`, and for a laptop add it to `laptops` too. Then add the rules for the host's own key secrets, both `users ++ [system.<host>]`:
   - `<host>-retiolum-privateKey-ed25519.age`
   - `<host>-hyprspace-privateKey.age`
2. Encrypt the keys:

   ```sh
   cd secrets
   nix run github:ryantm/agenix -- -e $h-retiolum-privateKey-ed25519.age < $k/retiolum
   nix run github:ryantm/agenix -- -e $h-hyprspace-privateKey.age < $k/hyprspace
   ```

The shared secrets come after the configuration, so you know which ones the host reads: see [Re-encrypt the shared secrets](#re-encrypt-the-shared-secrets).

## Write the configuration

Both kinds:

- `lib/machines.nix`: `hostKey`, `system`, `inherit sshPort`, `hyprspace.id`, and `retiolum = { ipv4; ipv6; }` from the address files `add-host` wrote for the host (see step 3 of [Make the keys](#make-the-keys)).
- `systems/<host>/configuration.nix`:
  - `networking.hostName`
  - `networking.retiolum = pkgs.lib.niveum.retiolumAddresses.<host>`
  - `system.stateVersion`, set to the installer's release
  - `hardware-configuration.nix`, which you generate on the target (see [Install](#install)); the file must exist before the host evaluates
- `flake.nix`: a `nixosConfigurations.<host>` built from the profiles of its kind.
- `configs/ssh.nix`: an ssh alias in the `settings` of `programs.ssh`, if wanted: `hostname` (an address or `<host>.r`), `user` (`root` on servers, `kfm` on laptops) and `port = pkgs.lib.niveum.sshPort`, like the existing ones. `<host>.niveum` is derived without it.
- `.github/workflows/niveum.yml`: a build matrix entry. aarch64 hosts need the arm runner.
- `AGENTS.md`: the machines table.
- A root password is optional. ful sets `users.users.root.hashedPasswordFile` from `ful-root.age`; makanek has none. Add one the same way only if you want it.

Then do the steps for the host's kind.

## Laptop-only steps

- **Modules:**
  - in `flake.nix`, add the host's `nixos-hardware` module;
  - in `configuration.nix`, import `configs/default.nix` and whichever of `networkmanager.nix`, `home-wifi.nix` and `battery.nix` apply.
- **Syncthing:**
  1. Run `nix shell nixpkgs#syncthing --command syncthing generate --home $k/syncthing`, then `nix shell nixpkgs#syncthing --command syncthing device-id --home $k/syncthing`. Put the ID into `syncthingId`.
  2. Encrypt `$k/syncthing/cert.pem` and `key.pem` as `<host>-syncthing-cert.age` and `<host>-syncthing-key.age`, each for `users ++ [system.<host>]`: add the two rules to `secrets/secrets.nix` first, then run `nix run github:ryantm/agenix -- -e <name>.age < <file>` in `secrets/`, as for the other keys.
  3. In `configuration.nix`, declare them as fatteh does:

     ```nix
     age.secrets = {
       syncthing-cert.file = ../../secrets/<host>-syncthing-cert.age;
       syncthing-key.file = ../../secrets/<host>-syncthing-key.age;
     };
     ```

  4. Add the host to the folders' `devices` in `configs/syncthing.nix`.
  5. The host syncs only once it has a `hyprspace.ipv6` (see [After the first boot](#after-the-first-boot)): discovery is off.
- **User key:** the laptop's own ssh key (`~/.ssh/id_ed25519`, which `configs/niphas.nix` uses for signing) cannot exist before the install. After the first boot, run `ssh-keygen -t ed25519` as kfm on the laptop, put the public half into `sshKey`, and add `machines.<host>.sshKey` to `kieran.sshKeys` in `lib/default.nix`. Root, kfm and the service users everywhere accept those keys once you deploy. Registering the key at services outside this repo, such as GitHub, is up to you; retire-machine.md says to remove it from there when you retire the host. Evaluation does not need `sshKey` until you add it to that list.
- **Backups:** set `lib.niveum.restic.group.<host> = "personal"`.
- **`internalIp`:** reserve the address in the router, then set it in `lib/machines.nix`. The router's configuration isn't in this repo.

## Server-only steps

- **Modules:**
  - import `configs/restic-client.nix` and `configs/server-packages.nix`;
  - if it serves the web, also import `configs/nginx.nix`.
- **`externalIp`:** set it in `lib/machines.nix`.
- **Backups:** set `lib.niveum.restic.group.<host> = "server"`.
- **Monitoring:** `profiles.server` brings the node exporter and log shipping. Prometheus on makanek scrapes only what it's told about, so in `systems/makanek/monitoring/default.nix`:
  - add a scrape job like ful's, with the target `"<host>.h:${toString config.services.prometheus.exporters.node.port}"`. Without it, `BackupStale` and the disk alerts never see the host;
  - add the host to `probedHosts`, if it is always on.

  The scrape runs over hyprspace, so it needs the host's `hyprspace.ipv6`, which exists only after the first boot.
- **DNS:** put public names in `dnsconfig.js` (see [Change DNS records](../README.md#change-dns-records) in the README).

## Re-encrypt the shared secrets

A new host gets no shared secret automatically: no rule in `secrets/secrets.nix` uses the `systems` list. Add `system.<host>` to the recipients of every shared secret the host reads. `grep -rn 'age.secrets' configs systems/<host>` shows what its modules ask for. Usually these are:

- **Laptop:** `wifi.age`, `restic-personal.age` and `restic-personal-ssh.age`. Rules that say `laptops` cover it already; rules that name the existing laptops, like the email passwords, need the new name added.
- **Server:** `restic-server.age` and `restic-server-ssh.age`.

Then re-encrypt, so the changed secrets open with the new key:

```sh
cd secrets
nix run github:ryantm/agenix -- -r -i <kmein's key or the paper key>
```

## Install

Before you leave the workstation:

1. Run `nix run .#mock-secrets` and `git add` every new file. Flake evaluation does not see untracked ones.
2. Catch typos while they are cheap: put a stub in `systems/<host>/hardware-configuration.nix`, evaluate, and delete the stub.

   ```sh
   echo '{ fileSystems."/" = { device = "none"; fsType = "tmpfs"; }; boot.loader.grub.enable = false; }' > systems/<host>/hardware-configuration.nix
   git add systems/<host>/hardware-configuration.nix
   nix eval --raw '.?submodules=1#nixosConfigurations.<host>.config.system.build.toplevel.drvPath'
   git rm -f systems/<host>/hardware-configuration.nix
   ```

   This stub evaluated makanek in a scratch copy of this repo. It is untested for laptops and for a host that does not exist yet.
3. Push this repo to GitHub (`origin`), because the installer clones that copy, and push the secrets.

Steps 1 to 6 below run on the installer, except the `scp` in step 5.

1. Boot a NixOS installer on the target. For a server, use the provider's rescue system.
2. Partition the disk and mount it at `/mnt`.
3. Clone this repo from its public GitHub copy, which needs no login, and fetch the secrets submodule over https, because the installer has no ssh key. git prompts for the user `kfm` and the code password. The installer's Nix needs flakes switched on:

   ```sh
   export NIX_CONFIG='experimental-features = nix-command flakes'
   git clone https://github.com/kmein/niveum && cd niveum
   git -c submodule.secrets.url=https://private.code.kmein.de/niveum-secrets.git submodule update --init
   ```

4. Generate the hardware configuration into the clone, and `git add` it:

   ```sh
   nixos-generate-config --root /mnt --show-hardware-config > systems/<host>/hardware-configuration.nix
   ```

5. Copy the host key pair from your workstation to `/mnt/etc/ssh/`. The installer has no ssh key, so first run `passwd` on it to allow a root login (rescue systems come with their own). Then:

   ```sh
   # on the installer
   install -d -m 755 /mnt/etc/ssh
   # on your workstation
   scp $k/ssh_host_ed25519_key $k/ssh_host_ed25519_key.pub root@<installer>:/mnt/etc/ssh/
   # on the installer
   chmod 600 /mnt/etc/ssh/ssh_host_ed25519_key
   ```

   `ssh_host_ed25519_key` is the path NixOS's sshd reads by default; `configs/sshd.nix` does not override it.
6. Check that the host evaluates with the real hardware configuration, then install and reboot:

   ```sh
   nix eval --raw '.?submodules=1#nixosConfigurations.<host>.config.system.build.toplevel.drvPath'
   nixos-install --flake '.?submodules=1#<host>' --no-root-passwd
   ```
7. Copy `hardware-configuration.nix` back into your checkout and commit it, for example with `scp root@<installer>:<clone>/systems/<host>/hardware-configuration.nix systems/<host>/`.

## After the first boot

1. Log in as root over the server's `externalIp` or the laptop's `internalIp`, with the port spelled out: `ssh -p <sshPort> root@<address>`. Names like `<host>.r`, `<host>.h` and `<host>.niveum` don't work yet: the other machines learn the host's retiolum key, hyprspace peering and name only once you deploy them (step 4). Read off the addresses that exist only now, and put them into `lib/machines.nix`:
   - `hyprspace.ipv4` and `hyprspace.ipv6`: `ip -br addr show hyprspace`. Without `ipv6`, the host is left out of `hyprspaceOnly`.
   - `torAddress`: `cat /var/lib/tor/onion/ssh/hostname` (the `ssh` onion service of `configs/sshd.nix`; the file's location comes from the tor module, not from this repo).
2. Commit and push this repo (to GitHub) and the secrets.
3. Deploy the new host first: `nix run '.?submodules=1#deploy-<host>'`. `try-connect` probes the `internalIp`, `externalIp`, hyprspace and retiolum addresses in `lib/machines.nix` and takes the first to answer, so this first deploy goes over `externalIp` or `internalIp`; Tor is used only once `torAddress` is set. A laptop away from your LAN can't be reached that way: run `sudo nixos-rebuild switch --flake '.?submodules=1#<host>'` on it instead.
4. Deploy every other machine except mouneh, which has no deploy app and updates itself. The others learn the new host's retiolum key, hyprspace peering, host key pin and names only from their own configuration.
5. Delete `$k`.
