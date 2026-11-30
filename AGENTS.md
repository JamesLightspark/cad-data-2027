# cad-data repository guidelines

Canada-wide data gathering for HomeIQ: addresses, building footprints, LiDAR and EnerGuide audits per registry unit. Read [docs/proposal.md](docs/proposal.md), [docs/implementation-plan.md](docs/implementation-plan.md) and the newest entry of [docs/ledger.md](docs/ledger.md) before changing anything. Full conventions: [docs/conventions/haskell-bootstrap.md](docs/conventions/haskell-bootstrap.md).

## Process

- Work from the implementation plan, tranche by tranche, in topological order. Run the full suite at the end of a tranche, not after every small change.
- Record every session in `docs/ledger.md`: done, deferred, unverified, decisions.
- No scripting languages other than shell launchers in `scripts/`. Every operation is a Haskell executable command and a Yesod endpoint.

## Build

- Stack with hpack: edit `package.yaml`, never a `.cabal` file. Snapshot in `stack.yaml` (latest LTS for the GHC in use, else latest nightly).
- `scripts/gotest.sh` builds and runs tests; `scripts/goghci.sh` opens GHCi on the library and tests.
- `-Wall -Werror`. No partial functions, no incomplete pattern matches, no `error`.

## Code

- GHC2024 plus `NoFieldSelectors`, `OverloadedRecordDot`, `DuplicateRecordFields`. Record syntax for all non-trivial data; no positional construction or matching of records.
- Expected failures are `Either` values with typed errors; one failed unit never stops a run.
- 4-space indent, explicit export lists, import lists in lexicographic order.
- Components in subdirectories with a local `Types` module (for example `CadData/Source/Nar/Types.hs`).
- Libraries: Yesod, Persistent and esqueleto (PostgreSQL), megaparsec, async and STM, Hedgehog and hspec. Native libraries through FFI when no good Haskell library exists (GDAL).
- Owned schema `cad` is migrated by Persistent; foreign databases (HomeDat, DigitalAudit) are never migrated. Complex SQL lives in versioned functions created at startup by `CadData.Db.Conditioning`.

## Data and secrets

This repository is public. Never commit downloaded data, Lightspark-held EnerGuide extracts, connection strings or credentials. Runtime data goes under `data/`, which is ignored.
