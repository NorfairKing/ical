{ linkFarm, fetchurl }:
let
  rfc = number: hash: {
    name = "rfc${number}.txt";
    path = fetchurl {
      url = "https://www.rfc-editor.org/rfc/rfc${number}.txt";
      inherit hash;
    };
  };
  erratum = rfcNumber: number: hash: {
    name = "errata/rfc${rfcNumber}/${number}.html";
    path = fetchurl {
      url = "https://errata.rfc-editor.org/eid${number}";
      inherit hash;
      # The rest of the page holds navigation and lists of updating RFCs, which
      # change over time and would break the hash.
      postFetch = ''
        sed -n '/Errata-ID:/,/Action Buttons/p' "$out" > "$TMPDIR/erratum"
        mv "$TMPDIR/erratum" "$out"
      '';
    };
  };
in
linkFarm "ical-specs" [
  (rfc "5545" "sha256-wlb4CUedmKoj1xu9FlizgA6p8T9BylblnI0t4bMcv8s=")
  (rfc "6868" "sha256-8QOoiaUbSmKbhqLDNp8W5MhYOCiZ7fyArrhQJCFAjnw=")
  (rfc "7986" "sha256-yWgg0W4BYOqc3EjUqPvVwZVe2Fv2OXAyI6SUbw8nzAg=")
  (erratum "5545" "1911" "sha256-w8CHstV8/3N9BNU7ZOVdCKcJCczi2Lfh6aA+jNimI5M=")
  (erratum "5545" "1913" "sha256-XKNmyIXUJaQC5Z9kOYOpEaMZo5a7cRdidH+ui4vedZk=")
  (erratum "5545" "1916" "sha256-WpxvYhyq7+2KLCM9ECQ8mDEgu4Yd9FhtuWbl8WLcr3U=")
  (erratum "5545" "2038" "sha256-PtfwIRiel06LFSfARuf0m8qXuv6f66LCd99w+yb0w+o=")
  (erratum "5545" "2039" "sha256-mbLzzLVq+f5Qa3Lj+y/+Z7WzNhh6LBoNYLKk58gu5gQ=")
  (erratum "5545" "2497" "sha256-Co/rcigiBBWRG/uwZEOa0qtELxWEsok4l0icCmVVWRo=")
  (erratum "5545" "2516" "sha256-GhNic8CCLB/pnUF+H7bph1hDA10/hsYwiMJq8A8Mvso=")
  (erratum "5545" "2527" "sha256-7s949s+OJCnlk5J/Yj06vlX+lvEgRbK4LYOnI2kgabs=")
  (erratum "5545" "2677" "sha256-6J6jVv3EboVDzY+paAyi14whsZ0ROLPIWM2/+1CUTLw=")
  (erratum "5545" "3740" "sha256-+sDm1lN3LyfJ05iA6bMxD0cfARsaxsYXsk+EjRdumbY=")
  (erratum "5545" "3747" "sha256-4IzRpqCTUs1Ep/y2zSe5BI1/Ay73HujkqeHdZrVXsnE=")
  (erratum "5545" "3779" "sha256-mLmLfub7+/quJNuV4NTT05PIyeYM4HuiZCdQCXj6FMg=")
  (erratum "5545" "3883" "sha256-ofJI8uQaVrEGyL8FhmhI6f/PNzXdcZwT7YpEOjnbW4Y=")
  (erratum "5545" "4149" "sha256-ItN524/FwaC/WzGrRg037mdIKRSXGcCNCPoj2Qv6D/Y=")
  (erratum "5545" "4271" "sha256-dWdLBVkgpDSvZgh4FtqvVwJ2ki5bUnZVppslMzlSvAY=")
  (erratum "5545" "4414" "sha256-ZO0U5r+1oUq5jlK11uzs9+3aZaDCFcoviZ5SLXQ7bnY=")
  (erratum "5545" "5215" "sha256-3x/PZPL5kCzAHuHZ7ZcXva8tfUp7CprNroXZX8eZJ2I=")
  (erratum "5545" "5505" "sha256-h/ugQlWwEszCFKOc4E0HzaIYnlVvv70eGRpy+PUVpNU=")
  (erratum "5545" "5602" "sha256-C77l4cKgCeANWPIJKc843URn6jutSb1ZgKcyLqOXpTI=")
  (erratum "5545" "5794" "sha256-hhgCh0IHnvJOxoxpGciBJwLKMjYqFRT3+XgG9quBQng=")
  (erratum "5545" "5920" "sha256-1IlJh6YAGY/L1EA/JIGYrTbF05Vzs/3mn4rQyeBZsXg=")
  (erratum "5545" "6109" "sha256-yGdnbYhAsg+cl/+RoGq0SsW1a9QCND5bZ+FnBRoEGkg=")
  (erratum "5545" "6212" "sha256-7/inhS3frPcTY7LKkWfNTnACyqOXZEmrpZjDDYFky3I=")
  (erratum "5545" "6316" "sha256-bJCeLEA2s4ljKIAB9Nvpo2Dg7tR17bSDR8YCRiRyW3E=")
  (erratum "5545" "7332" "sha256-qkcR5+5qnffiWuOeDanmQN/PAmFh797YMZEePpKaBjI=")
  (erratum "5545" "7691" "sha256-NDwJHaZY3ruWLJz2ZDa13KDE3Jfko560XaZXFJWAtI8=")
  (erratum "5545" "7945" "sha256-4SFhXkn6Mp1fJvCy88FByfu1u73BQ6dtrKL7WzFH2sU=")
  (erratum "6868" "4383" "sha256-vA4SWJ+bd7FL+SnFVpU2c6WGakD/sKozKNanhC/SzD8=")
]
