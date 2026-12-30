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
    (jar "net/sf/biweekly/biweekly/0.6.8/biweekly-0.6.8" "sha256-QHevJaX5MqYJ/mo2kILDw4MYnopzsRG82zseA9pjX/s=")
    (jar "com/github/mangstadt/vinnie/2.0.2/vinnie-2.0.2" "sha256-91xHZ5+F2LsqhQgzjHf75NdVIOVRw7k/3lz5P3xeWcQ=")
    (jar "commons-codec/commons-codec/1.10/commons-codec-1.10" "sha256-QkHfqU5xHUNfKaRgSj4t5cSqPBZeI70Ga+b8H8QwlWk=")
    (jar "com/fasterxml/jackson/core/jackson-core/2.16.1/jackson-core-2.16.1" "sha256-9fjvkGCeZP7ILrkI5JfcfYGy65g/5Qm4cCkqGTzeTfs=")
    (jar "com/fasterxml/jackson/core/jackson-databind/2.16.1/jackson-databind-2.16.1" "sha256-uvio6+6PRe9ozdXi3Tkjs+KWwJN7luwLSAaqOjG8zR0=")
    (jar "com/fasterxml/jackson/core/jackson-annotations/2.16.1/jackson-annotations-2.16.1" "sha256-pHMHceakld03k6Qs24zmvduWx34V9AyY/Y2aeuCecoY=")
  ];
in
stdenv.mkDerivation {
  pname = "biweekly-echo";
  version = "0.0";
  src = ./.;
  nativeBuildInputs = [ jdk_headless ];
  buildPhase = ''
    javac -Werror -cp ${classpath} -d classes Echo.java
  '';
  # biweekly holds a floating date-time as an instant in the time zone of the
  # machine, and so moves one that this time zone skips by an hour.
  # UTC skips none.
  # The JVM warns on standard output when another one has locked its file with
  # performance data, which breaks the echo protocol.
  # The limit on the heap makes biweekly run out of memory equally fast on
  # every machine.
  installPhase = ''
    mkdir -p $out/bin $out/share
    cp -r classes $out/share/classes
    cat > $out/bin/biweekly-echo <<SCRIPT
    #!/bin/sh
    exec ${jre_headless}/bin/java -XX:-UsePerfData -Duser.timezone=UTC -Xmx512m -cp $out/share/classes:${classpath} Echo
    SCRIPT
    chmod +x $out/bin/biweekly-echo
  '';
}
