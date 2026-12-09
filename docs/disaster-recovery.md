# Disaster recovery

This page covers the case where everything at home is gone at once. You have lost the desktops and every key on them, including `kmein`'s ssh key and the desktops' host keys. Besides the paper key, those were the only recipients of the personal backup's secrets. The servers' host keys survive with the servers, so their secrets stay readable.

The way back is one chain. Do the steps in this order and stop after the last one:

1. [Check what survives](#check-what-survives).
2. [Get the secrets](#get-the-secrets).
3. [Open the restic repository](#open-the-restic-repository). If the storagebox repository is wiped, [open the old disk](#open-the-old-disk) instead.
4. [Reinstall a machine](#reinstall-a-machine).

[Upkeep](#upkeep), the sections after that, is for when nothing is wrong.

## Check what survives

- **The storagebox**: the `personal` and `server` restic repositories, plus the storagebox's own snapshots (Hetzner Console).
- **makanek and ful**, with the git repositories on makanek, among them the private secrets repository `niveum-secrets`. It is checked out as the `secrets/` submodule of this repository.
- **This repository**, public on GitHub.
- **The paper key**: an age key that exists only on paper, kept off-site. It is `paper` in `secrets/secrets.nix` and a member of `users`, so every secret is encrypted to it.
- **The old disk**: the restic repository from before the storagebox, plus a mirror of the secrets repository. It is kept off-site, in a different place from the paper.

The secrets repository comes either from private.code.kmein.de, which asks for the code password because no ssh key is left, or from the old disk. The paper key decrypts what it contains.

## Get the secrets

Clone this repository on any machine with Nix, then fetch the `secrets` submodule from one of two places:

- **private.code.kmein.de**: log in as `kfm` with the code password.
- **The old disk**: mount it read-only at `/media/disk`, not at `/mnt`, which the installer uses. Its files belong to another uid, hence `safe.directory='*'`.

```sh
git clone https://github.com/kmein/niveum && cd niveum
# from private.code.kmein.de:
git -c submodule.secrets.url=https://private.code.kmein.de/niveum-secrets.git submodule update --init
# or from the old disk:
git -c protocol.file.allow=always -c safe.directory='*' -c submodule.secrets.url=/media/disk/niveum-secrets.git submodule update --init
```

Open a shell with the tools you need, type the paper key into RAM, and decrypt the restic password and the storagebox's ssh key. `/dev/shm` is RAM, and the subshells' `umask` keeps the files private to you without leaking into later steps:

```sh
nix shell nixpkgs#age nixpkgs#restic     # starts a new shell; stay in it
(umask 077; cat > /dev/shm/paper)        # type the key from the paper, Ctrl-D
(umask 077
 age -d -i /dev/shm/paper secrets/restic-personal.age     > /dev/shm/pw
 age -d -i /dev/shm/paper secrets/restic-personal-ssh.age > /dev/shm/sbkey)
```

You can replace the storagebox's ssh key through Hetzner Console. The restic password exists nowhere except in these secrets.

## Open the restic repository

`lib.niveum.restic` in `lib/default.nix` holds the repository, the storagebox host and its pinned host key. The block below reads them from there. It uses fatteh's configuration only to reach these constants; any host would do.

The block is self-contained: it needs only `/dev/shm/pw` and `/dev/shm/sbkey`, so you can run it alone whenever you need the repository open again. Do not rerun the decrypt block of [Get the secrets](#get-the-secrets) for that, because it overwrites `/dev/shm/pw` with whatever `restic-personal.age` holds at that moment.

```sh
cfg=".?submodules=1#nixosConfigurations.fatteh.pkgs.lib.niveum.restic"
nix eval --raw "$cfg.knownHost" --apply 'k: builtins.concatStringsSep "," k.hostNames + " " + k.publicKey + "\n"' > /dev/shm/known_hosts
export RESTIC_REPOSITORY=$(nix eval --raw "$cfg.repositories.personal.repository")
export RESTIC_PASSWORD_FILE=/dev/shm/pw
sftp=$(nix eval --raw "$cfg.repositories.personal" --apply 'p: p.sftpCommand "/dev/shm/sbkey"')
sftp=${sftp//\'/}                                           # restic splits the command itself, so the quotes must go
sftp=${sftp/ssh /ssh -o UserKnownHostsFile=/dev/shm/known_hosts }
restic() { command restic -o "$sftp" "$@"; }
restic snapshots --latest 1 --host fatteh
```

The last command lists fatteh's newest snapshot. If it does, the repository is open. Both desktops back up the same paths (`configs/backup.nix`) into this repository, so take whichever snapshot is newest. If the repository was wiped or tampered with, restore a storagebox snapshot in Hetzner Console first.

To restore makanek or ful instead, use the `server` repository: replace `personal` with `server` and `restic-personal*.age` with `restic-server*.age`. `configs/backup.nix` lists only desktop paths; a server's paths are set next to each service (`git grep -n 'backups.niveum' systems`).

## Open the old disk

Use the old disk only if the storagebox repository is gone, or as the yearly test. It holds the restic repository from before the storagebox (`restic/`) and a mirror of the secrets repository. The repository opens with `secrets/restic.age`, which is also encrypted to the paper key. Restic encrypts the repository and the mirror is ciphertext, so the disk alone reveals nothing. Keep it away from the paper all the same: the paper decrypts both.

The disk is a second copy of the data that does not depend on Hetzner, frozen at its last refresh. Mount it at `/media/disk`, read-only for recovery and for the yearly test. Then define a helper that runs restic as root against it. `KEY` is an age or ssh private key that opens `restic.age`: the paper key, or `kmein`'s ssh key when you have it. `S` is the checkout's `secrets/` directory, fixed now so the helper survives a `cd`. `run0` starts root with a clean environment, hence the full paths. The name is not `r`, which zsh predefines as an alias:

```sh
KEY=/dev/shm/paper
S=$PWD/secrets
oldrestic() { run0 "$(command -v restic)" -r /media/disk/restic --password-command "$(command -v age) -d -i $KEY $S/restic.age" "$@"; }
oldrestic check --no-lock
```

A read-only mount cannot hold restic's lock file, so every command on it needs `--no-lock`. To restore from the disk, use it in place of the storagebox's repository in [Reinstall a machine](#reinstall-a-machine) step 6: `oldrestic restore latest --no-lock --target /mnt`. This takes the newest snapshot of any host; add `--host <desktop>` to pick one. `run0` is untested in the installer; see the note there.

## Reinstall a machine

You work in the installer, so the clone, your edits to `secrets/secrets.nix` and the rekeyed `.age` files exist only in its RAM, like everything in `/dev/shm`. A reboot wipes them. Push your changes before you reboot, and run [Get the secrets](#get-the-secrets) again for each further desktop.

The secrets are encrypted to the old host keys, so make the new machine's key before you install it.

The installer's shell is the user `nixos`, not root. Prefix with `sudo` what writes below `/mnt` or installs: `install`, `ssh-keygen`, `nixos-install` and the restore. Root's git also refuses the `nixos`-owned clone ("dubious ownership"), so if `nixos-install` complains, run `sudo git config --global --add safe.directory '*'` once. I have not run this procedure in an installer, so treat these `sudo` details as a starting point.

1. Boot the NixOS installer or mouneh, partition the disk and mount it at `/mnt`.
2. Generate the host key:

   ```sh
   sudo install -d -m 755 /mnt/etc/ssh
   sudo ssh-keygen -t ed25519 -N '' -f /mnt/etc/ssh/ssh_host_ed25519_key
   ```

3. Put its public key into `system.<host>` in `secrets/secrets.nix` and into `hostKey` in `lib/machines.nix`. Replace `systems/<host>/hardware-configuration.nix` with the output of `nixos-generate-config --show-hardware-config`.
4. Re-encrypt every secret to the new key: `(cd secrets && nix run github:ryantm/agenix -- -r -i /dev/shm/paper)`.
5. Install: `sudo nixos-install --flake '.?submodules=1#<host>'`.
6. Restore the backed-up paths from the newest snapshot of the desktop you are replacing (`<desktop>` is its host name, `fatteh` or `manakish`). This runs as root so that restic can set the files' owner; `sudo -E` keeps the `RESTIC_*` variables, and the `env` call keeps your `PATH`. Restic keeps absolute paths, so the files land under `/mnt/home/kfm/`; they are the directories listed in `configs/backup.nix`, among them `.ssh` and `.gnupg`:

   ```sh
   sudo -E env "PATH=$PATH" restic -o "$sftp" restore latest --host <desktop> --target /mnt
   ```

7. Push before you reboot, with the restored ssh key. Its public half is the `kmein` entry in `secrets/secrets.nix`; find the file under `/mnt/home/kfm/.ssh/`. The restored `known_hosts` may lack the two servers, because `configs/ssh.nix` pins keys instead. So the command below pins makanek from this repository and accepts GitHub's key on first use. The clone's remotes still point at https or the old disk, so set the ssh ones first. The installer's git has no identity, so set `user.name` and `user.email` too. Push `secrets` first, then this repository, whose commit records the new submodule revision:

   ```sh
   echo "[code.kmein.de]:22022 $(nix eval --raw '.?submodules=1#nixosConfigurations.fatteh.pkgs.lib.niveum.machines.makanek.hostKey')" >> /dev/shm/known_hosts
   export GIT_SSH_COMMAND="ssh -i /mnt/home/kfm/.ssh/<key> -o UserKnownHostsFile=/dev/shm/known_hosts -o StrictHostKeyChecking=accept-new"
   git -C secrets remote set-url origin ssh://git@code.kmein.de:22022/~/niveum-secrets.git
   git remote set-url origin git@github.com:kmein/niveum
   git -C secrets commit -am 'rekey' && git -C secrets push origin HEAD:master
   git commit -am '<host>: new host key' && git push origin master
   ```

8. Reboot. The restore also put an older copy of this checkout under `~/state/src/niveum`, which you will use from now on: run `git pull` and `git submodule update` there. The commits from step 7 are unsigned. Once `~/.gnupg` works, re-sign them with `git rebase -S @{upstream}` in each repository and force-push.

Do this for each desktop you want back. A desktop you reinstall gets a new key under its own name, which replaces the old one in `secrets/secrets.nix`. A desktop you do not reinstall keeps its old key as a recipient of every secret it was listed for, so [retire it](retire-machine.md). If the lost machines were stolen rather than destroyed, rekeying is not enough; follow "Lost or stolen" in that page. To add a machine under a new name, see [new-machine.md](new-machine.md).

## Upkeep

Do these while nothing is wrong, so the chain above still works on the day.

### Keep it working

- Keep `paper` in `users` in `secrets/secrets.nix`, and every secret encrypted to `users`.
- Keep the paper and the old disk in different places, neither of them at home.
- Keep the Hetzner account credentials (password, 2FA recovery codes) and the code password where losing the house does not lose them. The storagebox snapshots, the rescue systems and the code server sit behind them.
- Once a year, test the chain with the paper key: [get the secrets](#get-the-secrets), [open the restic repository](#open-the-restic-repository) and list the snapshots, then [open the old disk](#open-the-old-disk) with `KEY=/dev/shm/paper` and run `oldrestic check --no-lock`.

### Replace the paper key

Generate it on a machine you trust, outside any agent session:

```sh
age-keygen      # prints to stdout, writes no file; copy AGE-SECRET-KEY-1… by hand
age-keygen -y   # type it back from the paper, Ctrl-D: must print the same age1… recipient
```

Write it by hand rather than printing it, because the print spool keeps a copy. The key carries a checksum, so `age-keygen -y` catches typos.

Put the `age1…` recipient into `paper` in `secrets/secrets.nix`, then rekey with the old paper key or, if that is lost, with `kmein`'s ssh key:

```sh
(cd secrets && nix run github:ryantm/agenix -- -r -i <old paper key or kmein's key>)
```

Commit and push the `secrets` repository, then this one. Then [refresh the old disk](#refresh-the-old-disk): its mirror of the secrets repository is out of date until you do.

### Refresh the old disk

[Open the old disk](#open-the-old-disk) with `KEY` set to `kmein`'s ssh key or the paper key, but skip its `check`. Remount the disk writable with `run0 mount -o remount,rw /media/disk`; the lock restic takes needs that. Then back up again, using the `paths` and `--exclude` lines of `configs/backup.nix`, and replace the mirror. The mirror is cloned beside the old one first, so a failed clone leaves the old mirror intact:

```sh
oldrestic backup --tag offsite <the paths of configs/backup.nix> --exclude=<each --exclude from it>
git clone -q --mirror secrets /tmp/niveum-secrets.git
run0 rm -rf /media/disk/niveum-secrets.git && run0 cp -a /tmp/niveum-secrets.git /media/disk/
oldrestic check --read-data
```
