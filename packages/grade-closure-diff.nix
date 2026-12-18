{
  writers,
  lib,
  gawk,
}:
writers.writeDashBin "grade-closure-diff" ''
  exec ${lib.getExe gawk} -f ${./grade-closure-diff.awk}
''
