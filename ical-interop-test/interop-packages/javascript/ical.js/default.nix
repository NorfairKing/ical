{ fetchurl
, nodejs
, runCommand
}:
let
  icaljs = fetchurl {
    url = "https://registry.npmjs.org/ical.js/-/ical.js-2.2.1.tgz";
    hash = "sha512-yK/UlPbEs316igb/tjRgbFA8ZV75rCsBJp/hWOatpyaPNlgw0dGDmU+FoicOcwX4xXkeXOkYiOmCqNPFpNPkQg==";
  };
in
runCommand "icaljs-interop" { } ''
  mkdir -p $out/lib/node_modules/ical.js $out/bin
  tar xzf ${icaljs} --strip-components=1 -C $out/lib/node_modules/ical.js
  cp ${./echo.mjs} $out/lib/echo.mjs
  cp ${./expand.mjs} $out/lib/expand.mjs
  for program in echo expand; do
    cat > $out/bin/icaljs-$program <<SCRIPT
  #!/bin/sh
  exec ${nodejs}/bin/node $out/lib/$program.mjs
  SCRIPT
    chmod +x $out/bin/icaljs-$program
  done
''
