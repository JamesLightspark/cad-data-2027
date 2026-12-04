# Implementation plan: cad-data

Follows [proposal.md](proposal.md). Progress, deferrals and notes are kept 1:1 in [ledger.md](ledger.md).

Tranches are ordered so each one builds on compiled, tested work from the last. Run the full test suite at the end of each tranche, not after every change.

## Priority: NAR address loader end to end (do this first)

Decision 30 Nov 2026 (James): build the address loader before anything else, using the parts of tranches 1 and 3 it needs, and retire the Python prototype once it matches.

Scope (no database yet; files out, like the prototype):
- From tranche 1: `CadData.Registry.*` (read `config/units.csv`), `CadData.Source.Nar.Types` and `.Row` (header-driven rows, the real 2026 layout in the ledger), `CadData.Geo.BBox`.
- From tranche 3: `CadData.Source.Nar.Ingest`: stream `NAR_*.zip` entry by entry (own `CadData.Archive.Zip` on `zlib`; see ledger 3 Dec), only the province files the selected units need; pass 1 keeps `LOC_GUID -> (unit, CSD, lat, lon)` for target CSDs; pass 2 joins address rows on `LOC_GUID`, falling back to `BG_X`/`BG_Y` through `CadData.Geo.Lambert`.
- Executable `cad-cli nar --zip PATH --out DIR [--units R001,...] [--prov ON,QC]`, writing `DIR/units/<id>_<name>/addresses_nar.csv` and `DIR/nar_stats.json` with the same columns and stats keys as the prototype, so outputs diff directly. Use a local zip when given; network download comes later.
- Must run in bounded memory on the full file (keep only target-CSD locations).

Exit test (`scripts/exit-test.sh`, `cad-cli nar-compare`), on the 15 largest client units (R001-R008, R010, R029, R030, R032, R036, R037, R038) against the prototype output in `~/Projects/cad-data-2027/cad2027/` (6,908,527 addresses):
1. Per unit, `addresses`, `residential`, `locations`, `residential_locations` and `no_coords` equal the prototype's `nar_stats.json`.
2. Per unit, the sets of `ADDR_GUID` are identical.
3. For each `ADDR_GUID`, latitude and longitude agree within 1e-6 degrees.
4. Record the comparison in the ledger. Then retire the Python: delete `cad_fetch.py`, `cad_fetch_OLD_*.py` and `run_top15.sh` from Drive › 0.0 2027 CAD Data and from `~/Projects/cad-data-2027`.

Tranches below then continue in order, minus what this priority work already delivered.

## Tranche 0: scaffold

- `stack.yaml` pinned to `nightly-2026-11-30` (GHC 9.12.4); `package.yaml` with GHC2024, modern record extensions and `-Werror`.
- Conventions: `AGENTS.md` and `docs/conventions/haskell-bootstrap.md`.
- First pure module, `CadData.Geo.Lambert` (EPSG:3347 both ways), with hspec and Hedgehog tests.
- `config/units.csv`: the 369 registry units with CSD codes.
- `scripts/goghci.sh`, `scripts/gotest.sh`.

Exit: `stack build --test --no-run-tests && stack test` passes.

## Tranche 1: pure core

- `CadData.Registry.Types`, `CadData.Registry.Parse`: units, CSD codes and waves (no client flags: the repository is public) from `config/units.csv` (megaparsec, with line and column errors).
- `CadData.Source.Nar.Types`, `CadData.Source.Nar.Row`: NAR location rows (`LOC_GUID`, `CSD_CODE`, latitude/longitude) and address rows (no `CSD_CODE`; joined to locations on `LOC_GUID`), header-driven so column order changes do not break parsing. Coordinates from the location; `BG_X`/`BG_Y` via `CadData.Geo.Lambert` only as fallback. See the ledger for the observed layout.
- `CadData.Geo.BBox`: per-unit bounding boxes, padded.
- Hedgehog properties: CSD-to-unit assignment is a function (each CSD maps to one unit, the most advanced wave first); bbox contains every input point.

New dependencies: `bytestring`, `containers`, `megaparsec`, `text`, `vector`.

## Tranche 2: persistence

- Owned Persistent models in `config/models/cad.persistentmodels`: `Unit`, `UnitCsd`, `Source`, `Run`, `UnitOutput`, `Job`.
- `CadData.Db.Migrate` (owned schema only) and `CadData.Db.Conditioning` (versioned SQL functions, for example `cad_unit_bbox_v1`), run at startup.
- `cad-cli registry import config/units.csv` and `cad-cli registry list`.

New dependencies: `persistent`, `persistent-postgresql`, `esqueleto`, `monad-logger`, `resourcet`, `yaml`.

## Tranche 3: network sources

- `CadData.Http`: one `http-conduit` manager, retries with backoff, resumable downloads into a content-addressed cache (`data/cache/<sha256>`).
- `CadData.Source.Nar.Ingest`: newest-first release discovery, streaming zip read (`zip` conduit API), per-unit address files plus stats in `UnitOutput`.
- `CadData.Source.Lidar`: STAC search per unit bbox, item index stored per unit, optional COG download; coverage flag per unit.
- `CadData.Source.EnerGuide`: yearly FSA CSVs, per-FSA counts joined to units through their FSAs.

New dependencies: `aeson`, `async`, `conduit`, `conduit-extra`, `http-conduit`, `http-types`, `stm`, `zip`.

## Tranche 4: footprints via GDAL FFI

- `cbits/` plus `CadData.Gdal.FFI` (open dataset, iterate a layer with an attribute filter, copy features) and a safe `CadData.Gdal` wrapper using `bracket`, returning `Either`.
- `CadData.Source.Odb`: ODB v3 province GeoPackages, filtered by `csduid` into PostGIS `cad.footprint` (owned table, geometry reprojected to EPSG:4326).
- `CadData.Source.Microsoft`: fallback for units with no ODB municipal source (Winnipeg, Saskatoon, Langley Township, Brandon, Vernon, most of the Sunshine Coast), clipped by unit bbox.
- Québec units: Référentiel québécois sur les bâtiments preferred when newer than ODB.

Native requirement: `libgdal` and `pkg-config`, as in `lightspark-platform`.

## Tranche 5: jobs, server and CLI parity

- `CadData.Jobs`: durable queue in `cad.job`, worker pool (`async`) with STM progress; cancellation-safe.
- `CadData.Globals`: one TVar record for settings and worker handles, with a small accessor API.
- Yesod: `GET /api/units`, `GET /api/units/#UnitId`, `POST /api/jobs`, `GET /api/jobs/#JobId`, `GET /api/manifest.csv`; configuration via `config/settings.yml`.
- `cad-cli` covers every endpoint's operation. The Python prototype is retired.

New dependencies: `yesod`, `yesod-core`, `warp`, `optparse-applicative`.

## Tranche 6: status client

- `web/` Vite and TypeScript client showing units by wave with per-source status, served by Yesod from its build manifest.

## Open questions

1. Where does the PostgreSQL/PostGIS instance run (Lightspark compute, a new managed instance, or a developer machine for the first waves)?
2. Should this repository be private? It is public today; the plan keeps data and credentials out of it either way.
3. Who confirms the NAR `BU_USE` residential codes and the Toronto offset handling (Luke or Lindsay)?
4. Should waves 3 and 4 include semi-detached and row homes (HomeDat is single-family only today)?
