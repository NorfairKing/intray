{ mkDerivation, base, bytestring, genvalidity
, genvalidity-bytestring, genvalidity-containers
, genvalidity-sydtest, genvalidity-sydtest-aeson, genvalidity-text
, genvalidity-time, genvalidity-typed-uuid, intray-api, lib
, QuickCheck, sydtest, sydtest-discover, text
}:
mkDerivation {
  pname = "intray-api-gen";
  version = "0.0.0.0";
  src = ./.;
  libraryHaskellDepends = [
    base genvalidity genvalidity-bytestring genvalidity-containers
    genvalidity-text genvalidity-time genvalidity-typed-uuid intray-api
    QuickCheck text
  ];
  testHaskellDepends = [
    base bytestring genvalidity-sydtest genvalidity-sydtest-aeson
    genvalidity-text intray-api QuickCheck sydtest text
  ];
  testToolDepends = [ sydtest-discover ];
  description = "Generators for intray-api";
  license = lib.licenses.mit;
}
