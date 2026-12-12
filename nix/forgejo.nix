{ mkDerivation, aeson, base, base64-bytestring, bytestring, conduit
, conduit-combinators, containers, fetchgit, filepath, generic-lens
, hspec, hspec-wai, http-api-data, http-client-tls, http-media
, http-types, lens, lib, monad-logger, mtl, optparse-generic
, path-pieces, safe-exceptions, servant, servant-client
, servant-client-core, servant-server, sop-core, stm, text, time
, transformers, uuid, vector, wai, wai-extra, warp
}:
mkDerivation {
  pname = "forgejo";
  version = "0.1.0.0";
  src = fetchgit {
    url = "https://github.com/uzinfocom-org/forgejo.git";
    sha256 = "1qbzi76r41xn54ad0qh7xysax8l9k78mw9d7ncbj4483knzsk2i1";
    rev = "6ccf9b393ed36694f9447f30e00e4f85c55baac4";
    fetchSubmodules = true;
  };
  libraryHaskellDepends = [
    aeson base base64-bytestring bytestring conduit conduit-combinators
    containers filepath generic-lens http-api-data http-client-tls
    http-media http-types lens monad-logger mtl optparse-generic
    path-pieces safe-exceptions servant servant-client
    servant-client-core servant-server sop-core stm text time
    transformers uuid vector wai wai-extra warp
  ];
  testHaskellDepends = [
    aeson base bytestring hspec hspec-wai http-api-data http-client-tls
    mtl servant servant-client servant-server text time
  ];
  homepage = "https://github.com/uzinfocom-org/forgejo";
  license = lib.meta.getLicenseFromSpdxId "BSD-3-Clause";
}
