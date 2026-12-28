{ buildDotnetModule
, dotnetCorePackages
}:
buildDotnetModule {
  pname = "icalnet-echo";
  version = "0.0";
  src = ./.;
  projectFile = "Echo.csproj";
  nugetDeps = ./deps.json;
  dotnet-sdk = dotnetCorePackages.sdk_8_0;
  dotnet-runtime = dotnetCorePackages.runtime_8_0;
  executables = [ "Echo" ];
  postFixup = ''
    mv $out/bin/Echo $out/bin/icalnet-echo
  '';
}
