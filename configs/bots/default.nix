{ ... }:
{
  imports = [
    ./logotheca.nix
    ./hesychius.nix
    ./nachtischsatan.nix
    ./celan.nix
  ];

  age.secrets.telegram-token-kmein.file = ../../secrets/telegram-token-kmein.age;
}
