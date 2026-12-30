# Version 4, because the version 3 of nixpkgs has many bugs that are fixed in it.
{ stdenv
, fetchFromGitHub
, cmake
, icu
, ninja
, perl
, pkg-config
}:
stdenv.mkDerivation (finalAttrs: {
  pname = "libical";
  version = "4.0.9";
  src = fetchFromGitHub {
    owner = "libical";
    repo = "libical";
    rev = "v${finalAttrs.version}";
    hash = "sha256-e+5PYqVG8dEaGz9S4rkqd6dcOZnavaWUk5Z6HZmRRM4=";
  };
  strictDeps = true;
  nativeBuildInputs = [ cmake icu ninja perl pkg-config ];
  buildInputs = [ icu ];
  cmakeFlags = [
    "-DLIBICAL_GLIB=False"
    "-DLIBICAL_BUILD_DOCS=False"
    "-DLIBICAL_GLIB_VAPI=False"
    "-DLIBICAL_GOBJECT_INTROSPECTION=False"
    "-DLIBICAL_JAVA_BINDINGS=False"
    "-DLIBICAL_BUILD_EXAMPLES=False"
    "-DLIBICAL_BUILD_TESTING=False"
  ];
})
