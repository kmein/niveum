# nix store diff-closures paints every delta the same red or green
BEGIN { u["KiB"] = 1024; u["MiB"] = 1024 ^ 2; u["GiB"] = 1024 ^ 3; u["TiB"] = 1024 ^ 4 }
{
  gsub(/\033\[[0-9;]*m/, "")
  if (match($0, /[+-][0-9.]+ [KMGT]iB$/)) {
    split(substr($0, RSTART), p, " ")
    bytes = (p[1] < 0 ? -p[1] : p[1]) * u[p[2]]
    # 8 KiB, below which nix shows nothing, to 1 GiB on a log scale
    s = int((log(bytes) / log(2) - 13) / 17 * 5 + 0.5); if (s > 5) s = 5; if (s < 0) s = 0
    # 256-colour cube, white towards pure red or green
    c = p[1] > 0 ? 16 + 36 * 5 + 7 * (5 - s) : 16 + 36 * (5 - s) + 6 * 5 + (5 - s)
    $0 = substr($0, 1, RSTART - 1) "\033[38;5;" c "m" substr($0, RSTART) "\033[0m"
  }
  print
}
