{ lib
, haskell
, symlinkJoin
, callPackage
, ...
}:
with lib;
with haskell.lib;
self: super:
let
  python-echo = callPackage ../ical-interop-test/interop-packages/python/icalendar { };
  libical-echo = callPackage ../ical-interop-test/interop-packages/c/libical { };
  icaljs-echo = callPackage ../ical-interop-test/interop-packages/javascript/ical.js { };
  ical4j-echo = callPackage ../ical-interop-test/interop-packages/java/ical4j { };
  rust-icalendar-echo = callPackage ../ical-interop-test/interop-packages/rust/icalendar { };
  ruby-icalendar-echo = callPackage ../ical-interop-test/interop-packages/ruby/icalendar { };
  golang-ical-echo = callPackage ../ical-interop-test/interop-packages/go/golang-ical { };
  go-ical-echo = callPackage ../ical-interop-test/interop-packages/go/go-ical { };
  sabre-vobject-echo = callPackage ../ical-interop-test/interop-packages/php/sabre-vobject { };
  icalnet-echo = callPackage ../ical-interop-test/interop-packages/dotnet/ical.net { };
  python-vobject-echo = callPackage ../ical-interop-test/interop-packages/python/vobject { };
  biweekly-echo = callPackage ../ical-interop-test/interop-packages/java/biweekly { };
  python-dateutil-expand = callPackage ../ical-interop-test/interop-packages/python/python-dateutil { };
  example-calendars = callPackage ../ical-interop-test/interop-packages/example-calendars { };
  icalPackages =
    let
      icalPkg = name:
        buildFromSdist (
          overrideCabal (self.callPackage (../${name}) { })
            (old: {
              doBenchmark = true;
              configureFlags = (old.configureFlags or [ ]) ++ [
                # Optimisations
                "--ghc-options=-O2"
                # Extra warnings
                "--ghc-options=-Wall"
                "--ghc-options=-Wincomplete-uni-patterns"
                "--ghc-options=-Wincomplete-record-updates"
                "--ghc-options=-Wpartial-fields"
                "--ghc-options=-Widentities"
                "--ghc-options=-Wredundant-constraints"
                "--ghc-options=-Wcpp-undef"
                "--ghc-options=-Werror"
                "--ghc-options=-Wno-deprecations"
              ];
            })
        );
    in
    {
      ical = icalPkg "ical";
      ical-gen = icalPkg "ical-gen";
      ical-recurrence = icalPkg "ical-recurrence";
      ical-recurrence-gen = icalPkg "ical-recurrence-gen";
      ical-spec-check = icalPkg "ical-spec-check";
      ical-interop-test =
        let
          interop-inputs = [
            python-echo
            libical-echo
            icaljs-echo
            ical4j-echo
            rust-icalendar-echo
            ruby-icalendar-echo
            golang-ical-echo
            go-ical-echo
            sabre-vobject-echo
            icalnet-echo
            python-vobject-echo
            biweekly-echo
            python-dateutil-expand
            example-calendars
          ];
        in
        overrideCabal (icalPkg "ical-interop-test") (old: {
          buildDepends = (old.buildDepends or [ ]) ++ interop-inputs;
          passthru.interop-inputs = interop-inputs;
          # The source distribution that the package builds from does not keep
          # the executable bit of the echo programs that the tests start.
          preCheck = (old.preCheck or "") + ''
            chmod +x test_resources/*
          '';
        });
    };
in
{
  inherit icalPackages;
  icalRelease = symlinkJoin {
    name = "ical-release";
    paths = attrValues self.icalPackages;
  };
} // icalPackages
