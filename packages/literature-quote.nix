{
  writers,
  lib,
  curl,
  jq,
}:
writers.writeDashBin "literature-quote" ''
  # -f: an error page would otherwise be posted as a quote
  QUOTE=$(${lib.getExe curl} -fLs https://logotheca.${lib.niveum.domain}/random.json) || exit 1
  printf '%s' "$QUOTE" | ${lib.getExe jq} -r '
    # some entries have "" instead of no field
    def present: select(. != null and . != "");
    (.text | sub("\\s+$"; "")),
    "",
    (
      [
        ([([.author, .translator] | map(present) | join("/")), .title] | map(present) | join(": ")),
        ((.pos // .page) | present | tostring | gsub("-"; "–"))
      ]
      | map(present)
      | join(", ")
      | present
      | "(\(.))"
    )
  '
''
