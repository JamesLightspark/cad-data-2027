#!/usr/bin/env bash
# Compatibility build for sandboxes that cannot reach Stackage or the GHC
# download servers but do have Ubuntu's archive (GHC 9.4 plus libghc-*-dev).
# GHC 9.4 predates GHC2024, so the generated .cabal is rewritten to GHC2021
# plus the extensions GHC2024 adds. The real build is scripts/gotest.sh.
#
#   apt-get install ghc hpack hspec-discover pkg-config libgdal-dev postgresql \
#     libghc-{aeson,base16-bytestring,cryptohash-sha256,digest,hedgehog,hspec,hspec-hedgehog,http-client,http-client-tls,http-types,megaparsec,monad-logger,optparse-applicative,persistent,persistent-postgresql,temporary,wai,warp,zlib}-dev
set -euo pipefail
cd "$(dirname "$0")/.."
work=dist-compat
mkdir -p "$work"
hpack --force . >/dev/null
sed -i -e 's/^\(\s*\)default-language: GHC2024/\1default-language: GHC2021/' \
       -e 's/^\(\s*\)default-extensions:/\1default-extensions:\n\1    DataKinds\n\1    DerivingStrategies\n\1    DisambiguateRecordFields\n\1    ExplicitNamespaces\n\1    GADTs\n\1    LambdaCase\n\1    MonoLocalBinds\n\1    RoleAnnotations/' \
       -e 's/base >=4.21/base >=4.17/' \
       cad-data.cabal
[ -x "$work/setup" ] || { printf 'import Distribution.Simple\nmain :: IO ()\nmain = defaultMain\n' > "$work/Setup.hs"; ghc -v0 -outputdir "$work/setup-o" -o "$work/setup" "$work/Setup.hs"; }
"$work/setup" configure -v0 --builddir="$work/build" --enable-tests --user
"$work/setup" build -v1 --builddir="$work/build"
"$work/setup" test --builddir="$work/build" --show-details=direct
