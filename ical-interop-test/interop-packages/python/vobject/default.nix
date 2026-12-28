{ writers
, python3Packages
}:
writers.writePython3Bin "python-vobject-echo"
{
  libraries = [ python3Packages.vobject ];
}
  (builtins.readFile ./echo.py)
