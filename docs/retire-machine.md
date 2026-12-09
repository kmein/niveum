# Retiring a machine

This page undoes what [new-machine.md](new-machine.md) did. Read it for the layout of `lib/machines.nix` and the `secrets` submodule.

Removing a machine from this repo only stops encrypting to it from now on. Whatever it could decrypt before, its disk still can, and git history keeps every old ciphertext. Its keys also keep working wherever they stay listed:

- **kartei**, krebs' registry of retiolum hosts: retiolum nodes accept its tinc key.
- **`secrets/secrets.nix`:** every secret that lists `system.<host>` opens with its host key.
- **`kieran.sshKeys`:** its laptop ssh key (`sshKey`) logs in everywhere.

If you can still reach the machine, wipe its disk first. Migrate any data you need before that. Wiping undoes nothing remote: all the keys above keep working until the steps below are done. None of those steps needs the machine.

In `secrets/secrets.nix`, "the age identity `kmein`" below means the ssh key named `kmein` there, not the krebs user `kmein` in kartei.

## Which section?

- **You can wipe the machine:** do [Retire it](#retire-it).
- **Lost, stolen or broken beyond repair, so you can't wipe it:** do [Retire it](#retire-it) first, up to the deploy in step 5. That cuts it off from hyprspace and stops the other machines from trusting its ssh keys; retiolum stays open until kartei's change propagates. Then do [Lost or stolen](#lost-or-stolen), which rotates what it could read. Rotating first would leave the thief with access to your other machines while you work.

## Retire it

1. **Remove it from kartei.** In a fork of [kartei](https://github.com/krebs/kartei), run `nix run .#remove-host` (or `git rm -r kmein/hosts/<host>`) and open a PR. After it merges, run `nix flake update kartei` here.
   - A laptop's user key may be in kartei as well, as `kmein/users/kmein-<host>`, linking into `kmein/ssh/`. Drop only what no remaining machine holds.
   - `kmein/users/kmein` is the krebs user `kmein`, whose key stockholm's own hosts accept for root (`krebs/2configs/default.nix`). Leave it.
   - [stockholm](https://github.com/krebs/stockholm) refers to kartei's names. Search it for the host: `krebs/2configs/mud.nix` lists the `kmein-*` users, and `krebs/3modules/kartei/overlay.nix` has an entry for each host. Open a stockholm PR for what you find, and get it merged before the kartei PR. Otherwise stockholm stops evaluating once it updates its kartei submodule.
2. **Remove it from this repo.**
   - `flake.nix`: its `nixosConfigurations` entry.
   - `systems/<host>/`.
   - `lib/machines.nix`: its entry. That also drops its hyprspace peering, host-key pins, `*.h` names and syncthing device.
   - `lib/default.nix`: `machines.<host>.sshKey` in `kieran.sshKeys`, and `hyprspaceNames.<host>`. Move the vhosts of those names to another host, or drop them: `configs/hyprspace.nix` makes every listed name a vhost check.
   - `configs/syncthing.nix`: its name in each folder's `devices`.
   - `configs/ssh.nix`: its short alias in `programs.ssh.settings`, if it has one. `<host>.niveum` is derived.
   - `systems/makanek/monitoring/default.nix`: its scrape job and its `probedHosts` entry.
   - `dnsconfig.js`: its public names.
   - `.github/workflows/niveum.yml`: its build matrix entry.
   - `AGENTS.md`: its row in the machines table.
3. **Hand over its backup role.** Remove it from `lib.niveum.restic.group`. If it is its group's `maintainer`, name another host of that group, or nobody prunes or checks the repository any more. Its snapshots stay. When you no longer want them, run `restic forget --host <host> --prune` against its group's repository. [Open the restic repository](disaster-recovery.md#open-the-restic-repository) shows how to set that up; use `repositories.<group>` and `restic-<group>*.age`.
4. **Remove its secrets.** In `secrets/secrets.nix`, remove `system.<host>`, its name from `laptops` if listed there, and every other occurrence (`grep -n 'system.<host>' secrets/secrets.nix` finds them). Delete the secrets that only it could read: `secrets/<host>-retiolum-privateKey-ed25519.age`, `<host>-hyprspace-privateKey.age`, and for a laptop `<host>-syncthing-cert.age` and `<host>-syncthing-key.age`; `ls secrets | grep <host>` lists any others, such as `ful-root.age`. Then rekey from `secrets/` so no shared secret stays encrypted to the host key, and refresh the manifest from the repo root:

   ```sh
   (cd secrets && nix run github:ryantm/agenix -- -r -i <private half of the age identity kmein, or the paper key>)
   nix run .#mock-secrets
   ```

   `secrets/` is its own repository: commit and push there, then commit the new submodule pointer here.
5. **Deploy every remaining machine.** Only that makes them drop the host as a hyprspace peer, stop pinning its host key and stop accepting its user key. Run `nix run '.?submodules=1#deploy-<host>'` for each remaining host, except mouneh: it has no deploy app and updates itself (see the README).
6. **Clean up outside the repo.**
   - A laptop: free its reserved address (`internalIp`) in the router, whose configuration isn't in this repo.
   - A server: cancel it, or remove it from the account, at its provider.
   - Remove its ssh key (`sshKey`) from every service where you registered it.
7. **Check nothing is left.** Run `git grep --recurse-submodules -i -w <host>` and `ls secrets | grep <host>`. Then evaluate each remaining host, as the README shows.

## Lost or stolen

Rekeying doesn't help against a disk that is already gone: it holds the private keys, and git history holds the ciphertexts they open. Change everything the machine could decrypt at its source: set a new password or token at the service, then encrypt it again. Until the kartei PR has propagated to other krebs members, assume retiolum still trusts the thief's tinc key; you can't shorten that delay.

The rules in `secrets/secrets.nix` say what the machine could decrypt:

- **A server:** its host key opens every secret that lists `system.<host>`; the grep from step 4 lists them. For a server that includes its group's restic secrets and its service credentials, for example `ful-root.age` and the other secrets naming it.
- **A laptop:** holds more. Treat everything in its home directory as disclosed: the ssh keys, `~/.gnupg` (revoke the key) and `~/.electrum` (move the funds to a new wallet). Check whether the private half of the age identity `kmein` lives in `~/.ssh`. If so, every secret is disclosed too, because `kmein` is a recipient of all of them.
- **The signing key:** a laptop's `~/.ssh/id_ed25519` (see `configs/niphas.nix`) is one private key copied onto every laptop; `signingKey` in `lib/default.nix` is its public half. It signs commits, and `kieran.sshKeys` lists it, so it logs in everywhere. A lost laptop holds it, so generate a new key, put its public half into `signingKey`, register it wherever the old one was (such as your `~/.ssh/allowed_signers` and GitHub), copy the private half to the remaining laptops, and deploy every machine again.
- **The backups:** if the machine could read its restic group's secrets (a laptop: `personal`; a server: its own group), do [Rotating the restic repository](#rotating-the-restic-repository).
- **The age identity `kmein` itself:** make a new one and put it into `users` in `secrets/secrets.nix`. The old identity is compromised, so rekey with the paper key (`-i <paper key>` as in step 4), then register the new one wherever the old one was registered outside this repo.

## Rotating the restic repository

restic can't change a repository's master key. `restic key add` and `restic key remove` only replace the password that unlocks it. Someone who had the password and the storagebox key may already have the master key, and only a new repository locks them out.

Do this for the group of the lost machine: `personal` for a laptop, `server` for makanek or ful. The two groups are different storagebox sub-accounts (`lib.niveum.restic` in `lib/default.nix`). Each repository sits at the path `restic` in its sub-account, so its URL has the form `sftp:<user>@<user>.your-storagebox.de:restic`.

1. **Replace the sub-account's ssh key.** In the Hetzner Console, replace the key with a new one; don't add one, or a thief keeps access. Encrypt its private half as `secrets/restic-<group>-ssh.age`. From now on the hosts' backups fail, because they still hold the old key. That is expected; step 4 ends it.
2. **Make the new password.** Decrypt the old one first, since the copy needs both, then generate the new one and encrypt it over the old secret:

   ```sh
   (cd secrets && nix run github:ryantm/agenix -- -d restic-<group>.age -i <key>) > /dev/shm/pw
   openssl rand -base64 32 > /dev/shm/pw-new
   (cd secrets && nix run github:ryantm/agenix -- -e restic-<group>.age) < /dev/shm/pw-new
   ```

3. **Copy the snapshots.** In the same shell, run only the code block of [Open the restic repository](disaster-recovery.md#open-the-restic-repository), with `<group>` for `personal` and the new ssh key as `/dev/shm/sbkey`. Skip the decrypt block of "Get the secrets": `/dev/shm/pw` already holds the old password, and that block would overwrite it with the new one. That sets `RESTIC_REPOSITORY` and `RESTIC_PASSWORD_FILE` to the old repository and defines the `restic` shell function from that page, which passes `-o "$sftp"`. Both repositories share the sub-account, so that one option serves both. Pick another path of the same sub-account for the new repository, for example `sftp:<user>@<user>.your-storagebox.de:restic-new`, and copy:

   ```sh
   new=sftp:<user>@<user>.your-storagebox.de:restic-new
   restic -r $new --password-file /dev/shm/pw-new \
     init --from-repo "$RESTIC_REPOSITORY" --from-password-file "$RESTIC_PASSWORD_FILE" --copy-chunker-params
   restic -r $new --password-file /dev/shm/pw-new \
     copy --from-repo "$RESTIC_REPOSITORY" --from-password-file "$RESTIC_PASSWORD_FILE"
   ```

   Then check the new repository before going on: `restic -r $new --password-file /dev/shm/pw-new snapshots` must list what the old one does, and `restic -r $new --password-file /dev/shm/pw-new check` must pass.
4. **Repoint the clients.** In `lib/default.nix`, make the path in the `storagebox` helper (`lib.niveum.restic`) a parameter, and pass the new path (`restic-new`) for this group's entry only. Deploy every host of the group right away. Their backups work again with the new key, password and path. Wait for each host's next backup to succeed.
5. **Delete the old repository.** restic has no command for that. Remove its directory over ssh with the same key, using the user, host and port 23 from `lib.niveum.restic`; check the path with `ls` first:

   ```sh
   ssh -p 23 -i /dev/shm/sbkey -o UserKnownHostsFile=/dev/shm/known_hosts <user>@<user>.your-storagebox.de ls
   ssh -p 23 -i /dev/shm/sbkey -o UserKnownHostsFile=/dev/shm/known_hosts <user>@<user>.your-storagebox.de rm -r restic
   ```

   The storagebox's own snapshots keep the old repository for a while, so it isn't gone at once. Delete the `/dev/shm` files when you are done.
