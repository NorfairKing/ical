{ fetchFromGitHub
, lib
, libical
, makeSetupHook
, python3Packages
, runCommand
}:
let
  sources = {
    biweekly = fetchFromGitHub {
      owner = "mangstadt";
      repo = "biweekly";
      rev = "0.6.8";
      hash = "sha256-zHHv4Bnnsxg3I4us723DrZwYl9ka3t1j5Sqs++igCBs=";
    };
    golang-ical = fetchFromGitHub {
      owner = "arran4";
      repo = "golang-ical";
      rev = "v0.4.0";
      hash = "sha256-VjIGAX5Ook5uMM+UxG1tn2+XauQNsZjZJ1Ni3cCh9yc=";
    };
    "ical.js" = fetchFromGitHub {
      owner = "kewisch";
      repo = "ical.js";
      rev = "v2.2.1";
      hash = "sha256-dFCQyxLENYKp3yjq/3167/GZeH5eQt0r1b9ImPONYc4=";
    };
    "ical.net" = fetchFromGitHub {
      owner = "ical-org";
      repo = "ical.net";
      rev = "v5.2.4";
      hash = "sha256-RJkUNDg2GCPhxovmHTjyxiMyeX2ILYtRWCMc2neDvSo=";
    };
    ical4j = fetchFromGitHub {
      owner = "ical4j";
      repo = "ical4j";
      rev = "ical4j-4.5.2";
      hash = "sha256-2A99ClVcuVdUp+G/m0zngg8zkOoHKOQZtQKpLzFljSg=";
    };
    libical = libical.src;
    python-icalendar = python3Packages.icalendar.src;
    python-vobject = python3Packages.vobject.src;
    ruby-icalendar = fetchFromGitHub {
      owner = "icalendar";
      repo = "icalendar";
      rev = "v2.14.0";
      hash = "sha256-6QUdKciqPjk3MD5MidYRZ8sfCZE8BXNDVpR8nX+CT9A=";
    };
    rust-icalendar = fetchFromGitHub {
      owner = "hoodie";
      repo = "icalendar";
      rev = "v0.17.18";
      hash = "sha256-LfNHubWm1TdOet1n6rDjtBqL6XYWln0rIR4K2RDerVo=";
    };
  };
  calendars = runCommand "example-calendars" { } (lib.concatStringsSep "\n" (lib.mapAttrsToList
    (name: source: ''
      mkdir -p $out/${name}
      (cd ${source} && find . -type f -iname '*.ics' -exec cp --parents --no-preserve=mode -t $out/${name} {} +)
    '')
    sources));
in
# [tag:ExampleCalendars]
# The tests find the calendars through the environment variable that this sets.
makeSetupHook
{
  name = "example-calendars-hook";
  substitutions = { inherit calendars; };
} ./setup-hook.sh
