# fatteh's hardware

Notes on the T480's parts that need more than the configuration says: the LTE modem, which is switched off, and the batteries.

## LTE modem

The WWAN card is an Intel XMM7360 (Fibocom L850-GL, PCI `8086:7360`). The in-kernel `iosm` driver binds it in its PCIe ("RPC") mode. `systems/fatteh/configuration.nix` takes it off the PCI bus at boot and blacklists `iosm`, because a bound modem never runtime-suspends and keeps the CPU package at pc3 or shallower.

### What works

ModemManager supports the RPC mode from 1.26 on. Releases before that refuse the modem with `Intel XMM7360 in RPC mode not supported`. Until 1.26 is in nixpkgs, ModemManager has to be built from upstream `main`, and `main` needs a libqmi newer than 1.38 (`QMI_WDS_PDP_TYPE_NON_IP`).

The modem is FCC-locked. ModemManager ships an unlock script for `8086:7360`, enabled through `networking.modemmanager.fccUnlockScripts`; it needs `xxd`, which the NixOS module puts on the service's path. The unlock lasts until the modem is next powered off and writes nothing to it.

With both, ModemManager creates the modem and NetworkManager lists it as a `gsm` device. A data connection has not been tried, since that needs a SIM.

The USB route (`AT+GTUSBMODE`) is not needed for this, and xmm7360-usb-modeswitch lists the T480 as not working with it.

### Trying it without changing the system

1. Bring the modem back. The udev rule removes it on every `add`, a rescan's included, so first activate a build without the rule with `switch-to-configuration test`. The blacklist only stops automatic loading, so load `iosm` by hand:

   ```sh
   run0 sh -c 'modprobe iosm; echo 1 > /sys/bus/pci/rescan'
   ```

2. Unlock it. `/dummy` stands in for the D-Bus path the script ignores; `$mm` is a ModemManager built from `main`:

   ```sh
   run0 systemd-run --wait --pipe \
     -p Environment=PATH=$(nix build --no-link --print-out-paths nixpkgs#xxd)/bin:/run/current-system/sw/bin \
     /run/current-system/sw/bin/bash "$mm/share/ModemManager/fcc-unlock.available.d/8086:7360" /dummy wwan0xmmrpc0
   ```

3. Run that ModemManager next to the system, with the stock one stopped:

   ```sh
   run0 systemd-run --unit=mm-test "$mm/sbin/ModemManager" --debug
   mmcli -m any
   ```

Stop it with `run0 systemctl stop mm-test`; a reboot undoes the rest.

### When the firmware does not start

After a resume the modem can stay in its boot ROM: `iosm` logs `PORT open refused, phase A-ROM` and the unlock script gets no answer. A reboot does not help, a cold start does: shut down, or hibernate, which powers the modem off as well.

## Batteries

There are two: the internal one (`BAT0`, 24 Wh) under the bottom cover, and the removable one (`BAT1`, 24, 48 or 72 Wh). The removable one can be swapped while running on the internal one. `configs/battery.nix` sets the charge thresholds on both.

Lenovo's retail numbers for the removable battery differ only in the last digit: 4X50M08810 is 24 Wh ("61"), …8811 is 48 Wh ("61+"), …8812 is 72 Wh ("61++"). The firmware may refuse to charge a battery Lenovo did not make or authorize. After inserting a new one, check that it charges and holds what it claims:

```sh
cat /sys/class/power_supply/BAT1/{manufacturer,model_name,status,energy_full_design,energy_full}
```

`energy_full` is only meaningful after a full charge, so raise `charge_control_end_threshold` to 100 for that one charge.
