{ mkDerivation, aeson, base, bytestring, http-client, http-types
, lib, mtl, network, network-uri, path, path-io, port-utils, stm
, sydtest, sydtest-discover, sydtest-typed-process, sydtest-wai
, text, typed-process, unliftio-core, wai, webdriver
}:
mkDerivation {
  pname = "sydtest-webdriver";
  version = "0.1.0.0";
  src = ./.;
  libraryHaskellDepends = [
    aeson base bytestring http-client http-types mtl network
    network-uri path path-io port-utils stm sydtest
    sydtest-typed-process sydtest-wai text typed-process unliftio-core
    webdriver
  ];
  testHaskellDepends = [
    base http-types network-uri sydtest sydtest-wai wai webdriver
  ];
  testToolDepends = [ sydtest-discover ];
  description = "A webdriver companion library for sydtest";
  license = "unknown";
}
