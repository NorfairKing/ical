{ linkFarm, fetchurl }:
let
  rfc = number: hash: {
    name = "rfc${number}.txt";
    path = fetchurl {
      url = "https://www.rfc-editor.org/rfc/rfc${number}.txt";
      inherit hash;
    };
  };
  # An RFC that comments refer to but that this repository does not implement,
  # so its quotes are checked but it need not be quoted in full.
  referencedRfc = number: hash: (rfc number hash) // { name = "referenced/rfc${number}.txt"; };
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
  (rfc "9253" "sha256-wLwklBepo9hmCu1E6fhWeuw/M5V6RX0z1kgxso40p0U=")
  (referencedRfc "2368" "sha256-uo/8QTiuDhslvxJQaKV9mYhjvn134kay5XV+M0KCQ88=")
  (referencedRfc "2396" "sha256-Z4ZsCqplspNytMfKgP/fpsruglCIWT9Liylr/zwFzcc=")
  (referencedRfc "3986" "sha256-MQLa5LaM6+QDN3MDEvy2Eil7iShUcmfos9HuYAKy1oM=")
  (referencedRfc "4288" "sha256-dSt6W1LN5v5NzvyWvPdFjmN+LqW1VY12v0wR24vB15o=")
  (referencedRfc "5234" "sha256-/IcQIPU7qmtg/Gg1xVe0M/ONU8XMQatW0DYisIT1OhI=")
  (referencedRfc "5646" "sha256-XZUV8FMWPIDnKUqE0YIX3INHGsx8qpdz2irEDe7sgig=")
  (referencedRfc "7529" "sha256-y7CfpJQKmFM28d6Ah4CwwMo0ckyq1UMLL3P+qxZ4xYo=")
  (referencedRfc "9073" "sha256-6cUYshDGDJ364U73JJQup2K1u6ljSu979afUbkOrYkY=")
  (referencedRfc "9074" "sha256-NyXpE0JjJzswf3W3N1Jea/DgfVPLLai0AySFW2oWgM4=")
  (referencedRfc "10051" "sha256-Ep8NSjkgsSxPXeS0xA+TSLCGT+qcBjer4DAYPZHekqg=")
  (erratum "5545" "1911" "sha256-w8CHstV8/3N9BNU7ZOVdCKcJCczi2Lfh6aA+jNimI5M=")
  (erratum "5545" "1913" "sha256-XKNmyIXUJaQC5Z9kOYOpEaMZo5a7cRdidH+ui4vedZk=")
  (erratum "5545" "1916" "sha256-WpxvYhyq7+2KLCM9ECQ8mDEgu4Yd9FhtuWbl8WLcr3U=")
  (erratum "5545" "2038" "sha256-PtfwIRiel06LFSfARuf0m8qXuv6f66LCd99w+yb0w+o=")
  (erratum "5545" "2039" "sha256-mbLzzLVq+f5Qa3Lj+y/+Z7WzNhh6LBoNYLKk58gu5gQ=")
  (erratum "5545" "2495" "sha256-mseHkG7zo9Qe4rIFy3iOIaNfLuK82rQSqpyvvDYsNIE=")
  (erratum "5545" "2497" "sha256-Co/rcigiBBWRG/uwZEOa0qtELxWEsok4l0icCmVVWRo=")
  (erratum "5545" "2516" "sha256-GhNic8CCLB/pnUF+H7bph1hDA10/hsYwiMJq8A8Mvso=")
  (erratum "5545" "2527" "sha256-7s949s+OJCnlk5J/Yj06vlX+lvEgRbK4LYOnI2kgabs=")
  (erratum "5545" "2676" "sha256-3eHtrAToHGkKArvSiP9fr9AmXHipUFU6Mj1tHhQzhxo=")
  (erratum "5545" "2677" "sha256-6J6jVv3EboVDzY+paAyi14whsZ0ROLPIWM2/+1CUTLw=")
  (erratum "5545" "3038" "sha256-gQ0dokx6soPhKJJH93GCPakeQE06QVzoUD3XAvnGZLg=")
  (erratum "5545" "3405" "sha256-hKdFxSNZAASq91O4g/gp6zq2wXSABEu0i09lE7AEnZ0=")
  (erratum "5545" "3457" "sha256-i6MY8RjYCYnDlHF98lBXrEn+be0w0+84jiyIoELIQM0=")
  (erratum "5545" "3740" "sha256-+sDm1lN3LyfJ05iA6bMxD0cfARsaxsYXsk+EjRdumbY=")
  (erratum "5545" "3747" "sha256-4IzRpqCTUs1Ep/y2zSe5BI1/Ay73HujkqeHdZrVXsnE=")
  (erratum "5545" "3779" "sha256-mLmLfub7+/quJNuV4NTT05PIyeYM4HuiZCdQCXj6FMg=")
  (erratum "5545" "3883" "sha256-ofJI8uQaVrEGyL8FhmhI6f/PNzXdcZwT7YpEOjnbW4Y=")
  (erratum "5545" "4149" "sha256-ItN524/FwaC/WzGrRg037mdIKRSXGcCNCPoj2Qv6D/Y=")
  (erratum "5545" "4150" "sha256-DRaCfxFPTozVnrrVU0MLGMhZsCB3m8ws4/GU4BcNbcM=")
  (erratum "5545" "4271" "sha256-dWdLBVkgpDSvZgh4FtqvVwJ2ki5bUnZVppslMzlSvAY=")
  (erratum "5545" "4414" "sha256-ZO0U5r+1oUq5jlK11uzs9+3aZaDCFcoviZ5SLXQ7bnY=")
  (erratum "5545" "4606" "sha256-DF17y02e4QizUYleDUnhBd0lW84pVa02PZgL1hCn/t8=")
  (erratum "5545" "4626" "sha256-Z1kHUlFwELBv/9bZA6fTSsCIIR4jhq27Teri/dArcoY=")
  (erratum "5545" "5082" "sha256-lWGqLUUD1PedFTFekoMOu2e5WF8e2GPVjKiERot1/SQ=")
  (erratum "5545" "5214" "sha256-egE9AAGMuL6QPCeAPsh9MEipHU3jR28nkzvQ0IUe9b0=")
  (erratum "5545" "5215" "sha256-3x/PZPL5kCzAHuHZ7ZcXva8tfUp7CprNroXZX8eZJ2I=")
  (erratum "5545" "5505" "sha256-h/ugQlWwEszCFKOc4E0HzaIYnlVvv70eGRpy+PUVpNU=")
  (erratum "5545" "5602" "sha256-C77l4cKgCeANWPIJKc843URn6jutSb1ZgKcyLqOXpTI=")
  (erratum "5545" "5794" "sha256-hhgCh0IHnvJOxoxpGciBJwLKMjYqFRT3+XgG9quBQng=")
  (erratum "5545" "5872" "sha256-tEFrk11Tl7q366BR8TOj8dqdxj2nJrJCEhiS4eNjprU=")
  (erratum "5545" "5920" "sha256-1IlJh6YAGY/L1EA/JIGYrTbF05Vzs/3mn4rQyeBZsXg=")
  (erratum "5545" "6109" "sha256-yGdnbYhAsg+cl/+RoGq0SsW1a9QCND5bZ+FnBRoEGkg=")
  (erratum "5545" "6212" "sha256-7/inhS3frPcTY7LKkWfNTnACyqOXZEmrpZjDDYFky3I=")
  (erratum "5545" "6316" "sha256-bJCeLEA2s4ljKIAB9Nvpo2Dg7tR17bSDR8YCRiRyW3E=")
  (erratum "5545" "7332" "sha256-qkcR5+5qnffiWuOeDanmQN/PAmFh797YMZEePpKaBjI=")
  (erratum "5545" "7691" "sha256-NDwJHaZY3ruWLJz2ZDa13KDE3Jfko560XaZXFJWAtI8=")
  (erratum "5545" "7945" "sha256-4SFhXkn6Mp1fJvCy88FByfu1u73BQ6dtrKL7WzFH2sU=")
  (erratum "5545" "8398" "sha256-fp2zzvd1H6fHuj3UqM4PkC7Qjf0LS48L8R1kB+HczxM=")
  (erratum "6868" "4374" "sha256-GeHict8boxrvVpC8ockt+ITfpgXLsMguIcU8jJk6ihM=")
  (erratum "6868" "4383" "sha256-vA4SWJ+bd7FL+SnFVpU2c6WGakD/sKozKNanhC/SzD8=")
  (erratum "7986" "5449" "sha256-VH4bMioDqZznUR06IzQh+ZWTYVV9dsKmy3dB/BEjXB8=")
  (erratum "9253" "8156" "sha256-Rf2msVoVa51v/OL3BgI7RB3bUowi6cBa+oiNaWMEQiA=")
  (erratum "9253" "8157" "sha256-RwBu+SK3FwYbF2NoM15z6RCjrFtb+RUd9fu+OHJKjEQ=")
]
