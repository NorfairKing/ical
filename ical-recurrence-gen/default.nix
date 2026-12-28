{ mkDerivation, base, bytestring, conformance, conformance-gen
, containers, genvalidity, genvalidity-containers
, genvalidity-sydtest, genvalidity-time, ical, ical-gen
, ical-recurrence, lib, nonempty-containers, path, path-io
, QuickCheck, sydtest, sydtest-discover, text, time
}:
mkDerivation {
  pname = "ical-recurrence-gen";
  version = "0.0.0.0";
  src = ./.;
  libraryHaskellDepends = [
    base bytestring conformance conformance-gen containers genvalidity
    genvalidity-containers genvalidity-time ical ical-gen
    ical-recurrence path path-io sydtest text time
  ];
  testHaskellDepends = [
    base bytestring conformance conformance-gen containers
    genvalidity-sydtest genvalidity-time ical ical-gen ical-recurrence
    nonempty-containers path QuickCheck sydtest text time
  ];
  testToolDepends = [ sydtest-discover ];
  license = lib.licenses.mit;
}
