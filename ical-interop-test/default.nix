{ mkDerivation, base, bytestring, case-insensitive, conformance
, containers, genvalidity-sydtest, ical, ical-gen, ical-recurrence
, lib, network-uri, nonempty-containers, path, path-io, QuickCheck
, sydtest, sydtest-discover, text, time, transformers
, typed-process, unix
}:
mkDerivation {
  pname = "ical-interop-test";
  version = "0.0.0.0";
  src = ./.;
  libraryHaskellDepends = [
    base bytestring case-insensitive conformance containers
    genvalidity-sydtest ical ical-gen ical-recurrence network-uri
    nonempty-containers path path-io QuickCheck sydtest text time
    transformers typed-process
  ];
  testHaskellDepends = [
    base bytestring containers genvalidity-sydtest ical ical-gen path
    QuickCheck sydtest text time unix
  ];
  testToolDepends = [ sydtest-discover ];
  license = lib.licenses.mit;
}
