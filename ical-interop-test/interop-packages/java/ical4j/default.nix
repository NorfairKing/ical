{ fetchurl
, jdk_headless
, jre_headless
, lib
, stdenv
}:
let
  jar = path: hash: fetchurl {
    url = "https://repo1.maven.org/maven2/${path}.jar";
    inherit hash;
  };
  classpath = lib.concatStringsSep ":" [
    (jar "org/mnode/ical4j/ical4j/4.5.2/ical4j-4.5.2" "sha256-zpWgPJ/zVU1W2EBew/+8lWmFE0/5QtLc/RP6mejdn4M=")
    (jar "org/slf4j/slf4j-api/2.0.12/slf4j-api-2.0.12" "sha256-p5UCuKvfvXIoRqJ2kSJqQIhoLW01ZU+bgOKpzKz37Uc=")
    (jar "commons-codec/commons-codec/1.17.0/commons-codec-1.17.0" "sha256-9wDegKwnDQNE/ep0aCAdi5yAXlxkgzHDYZ8u4GfM/Fk=")
    (jar "org/apache/commons/commons-lang3/3.18.0/commons-lang3-3.18.0" "sha256-Tu6ujSDAeKu2SwFewVit04OsWBVxzdxFxo8MmuAjByA=")
    (jar "org/threeten/threeten-extra/1.8.0/threeten-extra-1.8.0" "sha256-UeTSHtxOlEf3dgwFDguu5119lz84e6YFoXq9xNJP1tg=")
  ];
in
stdenv.mkDerivation {
  pname = "ical4j-interop";
  version = "0.0";
  src = ./.;
  nativeBuildInputs = [ jdk_headless ];
  buildPhase = ''
    javac -Werror -cp ${classpath} -d classes Echo.java Expand.java
  '';
  # The JVM warns on standard output when another one has locked its file with
  # performance data, which breaks the echo protocol.
  installPhase = ''
    mkdir -p $out/bin $out/share
    cp -r classes $out/share/classes
    for program in Echo Expand; do
      cat > $out/bin/ical4j-''${program,,} <<SCRIPT
    #!/bin/sh
    exec ${jre_headless}/bin/java -XX:-UsePerfData -cp $out/share/classes:${classpath} $program
    SCRIPT
    done
    chmod +x $out/bin/*
  '';
}
