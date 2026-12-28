{ bundlerEnv
, ruby
, writeShellApplication
}:
let
  gems = bundlerEnv {
    name = "ruby-icalendar-echo-gems";
    inherit ruby;
    gemdir = ./.;
  };
in
writeShellApplication {
  name = "ruby-icalendar-echo";
  runtimeInputs = [ gems.wrappedRuby ];
  text = ''
    exec ruby ${./echo.rb} "$@"
  '';
}
