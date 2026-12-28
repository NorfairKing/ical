{ fetchFromGitHub
, php
, writeShellApplication
, writeText
}:
let
  vobject = fetchFromGitHub {
    owner = "sabre-io";
    repo = "vobject";
    rev = "4.6.1";
    hash = "sha256-pZUF9zh06ucHMyyGhz+XcFK1LKnno5rzRkC2FST8BLw=";
  };
  xml = fetchFromGitHub {
    owner = "sabre-io";
    repo = "xml";
    rev = "4.1.3";
    hash = "sha256-pf+GO+Rdq0XJvS/T1WYpJOY9xF9Mi+CSZE7YJ0B5eDs=";
  };
  uri = fetchFromGitHub {
    owner = "sabre-io";
    repo = "uri";
    rev = "3.1.3";
    hash = "sha256-P5UPyvRgZOixFeiI49w86hn56jXEA0cbKh8IngCkM7I=";
  };
  # The autoloading that composer would generate from the composer.json files
  # of these packages.
  autoload = writeText "autoload.php" ''
    <?php
    spl_autoload_register(function ($class) {
        $prefixes = [
            'Sabre\\VObject\\' => '${vobject}/lib/',
            'Sabre\\Xml\\' => '${xml}/lib/',
            'Sabre\\Uri\\' => '${uri}/lib/',
        ];
        foreach ($prefixes as $prefix => $dir) {
            if (strncmp($class, $prefix, strlen($prefix)) === 0) {
                $file = $dir . str_replace('\\', '/', substr($class, strlen($prefix))) . '.php';
                if (is_file($file)) {
                    require $file;
                }
                return;
            }
        }
    });
    require '${xml}/lib/Deserializer/functions.php';
    require '${xml}/lib/Serializer/functions.php';
    require '${uri}/lib/functions.php';
  '';
in
writeShellApplication {
  name = "sabre-vobject-echo";
  runtimeInputs = [ php ];
  text = ''
    exec php -d auto_prepend_file=${autoload} ${./echo.php} "$@"
  '';
}
