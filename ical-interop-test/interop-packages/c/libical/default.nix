{ stdenv
, libical
, pkg-config
}:
stdenv.mkDerivation {
  pname = "libical-echo";
  version = "0.0";
  src = ./.;
  nativeBuildInputs = [ pkg-config ];
  buildInputs = [ libical ];
  buildPhase = ''
    $CC -Wall -Werror -O2 -o libical-echo echo.c $(pkg-config --cflags --libs libical)
  '';
  installPhase = ''
    install -D libical-echo $out/bin/libical-echo
  '';
}
