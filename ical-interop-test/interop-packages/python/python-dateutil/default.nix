{ writers
, python3Packages
}:
writers.writePython3Bin "python-dateutil-expand"
{
  libraries = [ python3Packages.python-dateutil ];
}
  (builtins.readFile ./expand.py)
