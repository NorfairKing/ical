{ stdenv
, libical
, pkg-config
}:
stdenv.mkDerivation {
  pname = "libical-interop";
  version = "0.0";
  src = ./.;
  nativeBuildInputs = [ pkg-config ];
  buildInputs = [ libical ];
  buildPhase = ''
    for program in echo expand; do
      $CC -Wall -Werror -O2 -o libical-$program $program.c $(pkg-config --cflags --libs libical)
    done
  '';
  installPhase = ''
    install -D -t $out/bin libical-echo libical-expand
  '';
}
