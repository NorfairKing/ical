{ rustPlatform
}:
rustPlatform.buildRustPackage {
  pname = "rust-icalendar-echo";
  version = "0.0.0";
  src = ./.;
  cargoLock.lockFile = ./Cargo.lock;
}
