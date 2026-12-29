{ mkDerivation, base, bytestring, containers, fast-myers-diff, lib
, opt-env-conf, path, path-io, safe-coloured-text
, safe-coloured-text-terminfo, sydtest, sydtest-discover, tagsoup
, text, vector
}:
mkDerivation {
  pname = "ical-spec-check";
  version = "0.0.0.0";
  src = ./.;
  isLibrary = true;
  isExecutable = true;
  libraryHaskellDepends = [
    base bytestring containers fast-myers-diff opt-env-conf path
    path-io safe-coloured-text safe-coloured-text-terminfo tagsoup text
    vector
  ];
  executableHaskellDepends = [ base ];
  testHaskellDepends = [
    base path path-io safe-coloured-text sydtest text
  ];
  testToolDepends = [ sydtest-discover ];
  license = lib.licenses.mit;
  mainProgram = "ical-spec-check";
}
