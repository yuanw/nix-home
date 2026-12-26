{ trivialBuild, fetchFromGitHub }:

trivialBuild {
  pname = "ob-lean4";
  version = "0.1.0-unstable-2026-10-14";
  src = fetchFromGitHub {
    owner = "0xAX";
    repo = "ob-lean";
    rev = "58629de24722014a47dad650642f0d5249ad532f";
    hash = "sha256-XJSV8fgbPusZpjKVWyhRM53dMs1zy+2TcUW/ltBtoug=";
  };
}
