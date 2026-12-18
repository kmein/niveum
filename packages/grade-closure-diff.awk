# nix store diff-closures paints every delta the same red or green
BEGIN { u["KiB"] = 1024; u["MiB"] = 1024 ^ 2; u["GiB"] = 1024 ^ 3; u["TiB"] = 1024 ^ 4 }
match($0, /(\033\[[0-9;]*m)?[+-]?[0-9.]+ [KMGT]iB(\033\[[0-9;]*m)?$/) {
  size = substr($0, RSTART)
  # not every nix prints a sign, so the colour is what tells growth from shrinkage
  grows = size ~ /^\033\[31/ || size ~ /\+/
  if (grows || size ~ /^\033\[32/ || size ~ /-/) {
    head = substr($0, 1, RSTART - 1)
    gsub(/\033\[[0-9;]*m/, "", size)
    split(size, p, " ")
    bytes = (p[1] < 0 ? -p[1] : p[1]) * u[p[2]]
    # 8 KiB, below which nix shows nothing, to 1 GiB on a log scale
    s = int((log(bytes) / log(2) - 13) / 17 * 5 + 0.5); if (s > 5) s = 5; if (s < 0) s = 0
    # 256-colour cube, white towards pure red or green
    c = grows ? 16 + 36 * 5 + 7 * (5 - s) : 16 + 36 * (5 - s) + 6 * 5 + (5 - s)
    $0 = head "\033[38;5;" c "m" size "\033[0m"
  }
}
{ print }
