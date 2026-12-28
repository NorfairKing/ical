{ writers
, python3Packages
}:
writers.writePython3Bin "python-echo"
{
  libraries = [ python3Packages.icalendar ];
}
  (builtins.readFile ./echo.py)
