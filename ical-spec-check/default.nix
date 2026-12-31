{ mkDerivation, base, bytestring, containers, fast-myers-diff
, ghc-lib-parser, lib, opt-env-conf, path, path-io
, safe-coloured-text, safe-coloured-text-terminfo, tagsoup, text
, vector
}:
mkDerivation {
  pname = "ical-spec-check";
  version = "0.0.0.0";
  src = ./.;
  isLibrary = true;
  isExecutable = true;
  libraryHaskellDepends = [
    base bytestring containers fast-myers-diff ghc-lib-parser
    opt-env-conf path path-io safe-coloured-text
    safe-coloured-text-terminfo tagsoup text vector
  ];
  executableHaskellDepends = [ base ];
  license = lib.licenses.mit;
  mainProgram = "ical-spec-check";
}
