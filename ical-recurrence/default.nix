{ mkDerivation, base, conformance, containers, ical, lib, mtl
, nonempty-containers, time, validity
}:
mkDerivation {
  pname = "ical-recurrence";
  version = "0.4.0.0";
  src = ./.;
  libraryHaskellDepends = [
    base conformance containers ical mtl nonempty-containers time
    validity
  ];
  license = lib.licenses.mit;
}
