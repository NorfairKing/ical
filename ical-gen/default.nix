{ mkDerivation, base, bytestring, case-insensitive, conformance
, conformance-gen, containers, criterion, dlist, genvalidity
, genvalidity-bytestring, genvalidity-case-insensitive
, genvalidity-containers, genvalidity-criterion
, genvalidity-network-uri, genvalidity-sydtest, genvalidity-text
, genvalidity-time, genvalidity-vector, ical, lib, megaparsec
, network-uri, nonempty-containers, path, QuickCheck, sydtest
, sydtest-discover, text, time
}:
mkDerivation {
  pname = "ical-gen";
  version = "0.0.0.0";
  src = ./.;
  libraryHaskellDepends = [
    base bytestring case-insensitive conformance conformance-gen
    containers dlist genvalidity genvalidity-bytestring
    genvalidity-case-insensitive genvalidity-containers
    genvalidity-network-uri genvalidity-sydtest genvalidity-text
    genvalidity-time ical network-uri nonempty-containers path
    QuickCheck sydtest text time
  ];
  testHaskellDepends = [
    base bytestring case-insensitive conformance conformance-gen
    containers dlist genvalidity-sydtest genvalidity-text ical
    megaparsec network-uri nonempty-containers path QuickCheck sydtest
    text time
  ];
  testToolDepends = [ sydtest-discover ];
  benchmarkHaskellDepends = [
    base criterion genvalidity-criterion genvalidity-vector ical
  ];
  license = lib.licenses.mit;
}
