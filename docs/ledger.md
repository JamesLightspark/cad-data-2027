# Development ledger: cad-data

One entry per working session, newest first. Tracks [implementation-plan.md](implementation-plan.md) 1:1: what was done, what was deferred, and what the next session must know.

## Status by tranche

| Tranche | State | Built and tested |
| --- | --- | --- |
| 0. Scaffold | Done | GHC 9.4 compatibility build only (see 3 Dec); GHC 9.12 build pending |
| Priority: NAR address loader | Done: real-data exit test passed 7 Dec (15 units, 6.9M addresses) | GHC 9.4 build, 37 tests, synthetic Ontario-scale parity with the prototype |
| 1. Pure core | Mostly done (registry, NAR rows, bbox) | As above |
| 2. Persistence | Done | GHC 9.4 build; integration tests against PostgreSQL 16 |
| 3. Network sources | Done except EnerGuide | GHC 9.4 build; mock-server tests; real hosts blocked from the sandbox |
| 4. Footprints (GDAL FFI) | Done (ODB to files; PostGIS load deferred) | GDAL 3.8 FFI tests; Microsoft parity with the prototype |
| 5. Jobs, server, CLI | Done | GHC 9.4 build; queue and API tests against PostgreSQL; live smoke test |
| 6. Status client | Done | Vite build + tsc strict; headless Chrome screenshots, no console errors |

## 2026-12-07: real-data exit test PASSES; GitLab model code found

- **Exit test on real data: PASS.** NAR release 2026-06 (`NAR_202606.zip`, 1.67 GB, SHA-256 c87df8d3…) copied from James's Mac with the prototype's outputs for the 15 largest client units. `cad-cli nar`: 173 s, 1.1 GB maximum residency. `nar-compare`: all 15 units identical to the prototype, 6,908,526 addresses, 0 ids only on one side, 0 coordinate mismatches.
- Fixed: under a POSIX locale the loader could not create `R030_Montréal` / `R037_Québec City` ("cannot encode character"). `main` now sets the file-system and foreign encodings to UTF-8, not just stdout/stderr.
- Real data, phases 2 and 4–5 (no network needed): `locations` 240 s, 2.3 GB, 3,741,340 locations; `lidar-blocks` 63 s, 143 blocks, every location covered. `match` waits for footprints (ODB and Microsoft downloads are blocked from both the sandbox and the Mac workspace; the prototype's Microsoft files are on the Mac).
- GitLab (gitlab.com, group `lightspark`, 31 projects) reached through James's browser session. Phases 8–11 are in `compute-aws` (archetype clustering, cluster assignment, fuel dictionary, scores) and the Haskell `lightspark-platform` (XGBoost, H3). Decision (James, 7 Dec): phases 8–11 go into `lightspark-platform`, which reads cad-data's per-unit outputs; no model code in this public repository.
- Retiring the Python is now unblocked (exit test passed); still needs James's confirmation.

## 2026-12-06/07 (overnight): data-side steps of the 37-step process

Source: Lindsay's "Full Process Data Modelling of a Home" (Drive), 11 phases, 37 steps. Phases 8 to 11 (machine learning, archetypes, scoring) need the HomeIQ model code, which is still in GitLab. GitLab is not reachable from this sandbox (403); the public `engage3` and `engage3.0` repositories on GitHub are empty (the import failed on 26 Nov); `engage2` and `beta-lightspark-platform` were not opened in this session. The data-side steps are built from the document instead:

| Phase | Step(s) | Command | Output per unit |
|---|---|---|---|
| 1 | Data Gather: address, buildings | `nar`, `odb`, `footprints` (earlier) | `addresses_nar.csv`, `footprints_*.geojsonl` |
| 2 | Address_ProcessLocations | `locations` | `address_location_stats.csv` (nearest 5 locations: min, max, median, mean, SD) |
| 3 | Building_CompareLocations, Building_MatchAddressToBuild | `match [--max-distance 30]` | `matched_addresses.csv` (inside flag, nearest two footprints within 200 m with distances, area, addresses per building, MATCH inside/near/none) |
| 4-5 | Lidar_GenerateSatBlocks, LiDAR_MatchingBlocks | `lidar-blocks` | `<out>/lidar_blocks.csv` tracking file, `address_lidar_blocks.csv`, `lidar_blocks.geojson` |
| 7 | Audit_GatherFSA | `energuide [--min-audits 2500]` | `training_audits_fsa.csv` (all open-data columns plus GATHER_LEVEL, SOURCE_YEAR) |

Design notes:
- Distances are in StatCan Lambert (EPSG:3347) metres rather than UTM: conformal, one projection for all units, so it agrees with UTM well within a metre at city scale.
- `CadData.Geo.Grid`: a uniform grid with an exact k-nearest search (a Hedgehog test checks it against brute force). `CadData.Geo.Polygon`: area net of holes, even-odd containment, distance to edges.
- LiDAR blocks: 18 km tiles plus a 2 km overlap per side (at most 484 km², under the 500 km² portal limit, tested by property), shrunk to each tile's addresses, generated only when more than 1,000 addresses are uncovered (as the process document says). Longitude spans are sized at the southern edge so blocks stay within the budget. The status and request-ID columns are for whoever submits the requests (manual until the portal's API is confirmed).
- EnerGuide: the open data is FSA level. Unit FSAs come from NAR `MAIL_POSTAL_CODE`, widening to FSAs sharing two characters, then one, until the minimum; the process document's lat/lon bounding-box search needs address-level audits, which the open data does not have. The yearly CSVs are downloaded through the cache (or read from `<out>/raw/energuide_<year>.csv`).
- Per-unit statistics merge into `address_stats.json`, `match_stats.json`, `lidar_block_stats.json`, `energuide_stats.json` (`CadData.Stats`). One failed unit is logged and skipped.
- All new steps are `StepKind`s, so they run from the CLI, as jobs and through `POST /api/jobs`.

Checked: 71 tests pass, including PostgreSQL. Synthetic Ontario-scale run (Toronto and Ottawa, 466,668 addresses and 242,241 Microsoft footprints each): `locations` 28 s (406 MB), `match` 32 s (1.5 GB maximum residency: worth reducing before the largest units), `lidar-blocks` 6 s (35 blocks, every location covered).

Not verified: real data (Mac not connected; StatCan, NRCan and open.canada.ca blocked from the sandbox); the EnerGuide column names `CLIENTPCODE` and `EVALTYPE` were read from the real 2026 file on 4 Dec.

Later the same night:
- `cad-cli pipeline --out DIR --units ... [--zip NAR.zip]`: every data step in order (nar, locations, odb, footprints only where ODB found nothing, match, lidar-blocks, lidar, energuide, manifest). NAR must succeed; any later failure is logged and the pipeline continues; the summary lists each step's result. Synthetic run for Toronto and Ottawa: 2 min 36 s, ODB and the HRDEM STAC search failed on the sandbox's network block as expected, everything else completed.
- `match` rewritten as three lazy passes over the address file (locations, then nearest footprints and addresses per building, then rows streamed out): byte-identical output, maximum residency 441 MB for synthetic Toronto (was about 1.5 GB for two units).
- `locations`, `match`, `lidar-blocks` and `energuide` now record their runs in the database (`unit_output` kinds `address_locations`, `matched_addresses`, `lidar_block_coverage`, `training_audits`); the status page shows Matched, In LiDAR blocks and Training audits per unit, and its queue buttons run All steps, Match or Audits.
- Fixed: `lidar-blocks` read its tracking file lazily and then rewrote it, so a second run failed ("resource busy"); now read strictly, with a regression test. `runStep` catches file errors, so a failing step can no longer stop the pipeline. 72 tests pass.
- `manifest.csv` gains eight columns after the prototype's eleven: ODB footprints, median address spacing, addresses matched and %, locations in LiDAR blocks and %, EnerGuide training audits, and "Data complete (P1-P7)" (addresses, matches, LiDAR coverage and audits all present).
- Address standardization (`CadData.Address.Standardize`, phase 2 Address_ProcessFormat and phase 7 Full Address Cleaning): upper case, accents and punctuation stripped; English and French street types and directions to one form (ST/STR to STREET, BOUL/BLVD to BOULEVARD, O/OUEST to W ...); SAINT/ST, SAINTE/STE, MOUNT/MT unified in names; French articles after a French type dropped. Free text is parsed into unit, civic, name, type and direction ("5-123 Main St W", "45 rue de la Gauchetière O"); NAR's structured fields give the same `civic|name|type|direction` key.
- `cad-cli audit-match [--extract CSV ...]` (phase 7 Audit_GatherMatch, `CadData.Phase.AuditMatch`): matches the address-level EnerGuide extract Lightspark holds (columns `CLIENTADDR`, `CLIENTPCODE`, any case, per the "0.0 - EnerGuide Audit Data Dictionary" sheet) to each unit's NAR addresses. Levels, in order: same full key and postal code, then within the FSA, then unique in the unit, then civic and name within the FSA; `ambiguous` and `none` otherwise. Output `audits_matched.csv` (extract columns plus ADDR_GUID, LOC_GUID, ADDRESS_KEY, MATCH_LEVEL) and `audit_match_stats.json`; recorded as `unit_output` kind `matched_audits`. The extract is never committed: pass `--extract` or put the CSVs in `<out>/private/energuide_extract/`. Not in `pipeline`, because the extract is not open data. 89 tests pass, including PostgreSQL.
- Not verified: the held extract's real header and address formats (the files in Drive "EnerGuide Data / 003-EnerGuide Data" were not opened in this session).

## 2026-12-03 (later): tranche 6, status page

Done:
- `web/`: Vite and TypeScript (strict, no framework). Shows summary tiles (units, with NAR, with footprints, with LiDAR coverage, active and failed jobs); filters by wave, province, text and "missing data only"; a per-unit table (NAR addresses, buildings, ODB, Microsoft, LiDAR tiles); per-unit queue buttons (LiDAR needs NAR first; a button is disabled while a job of that step covering the unit is active); a bulk "Queue NAR for these units"; recent jobs with status. Refreshes every 5 s. `npm run dev` proxies `/api` to a running server.
- API: `GET /api/settings` (output folder); `/api/units` now includes `outputs` (latest output of each kind per unit, from the new `cad.cad_latest_outputs_v1()`). Yesod serves the built page at `/` and `/assets/*` from `web/dist` (settings key `web`), rejecting path segments that could escape it; without a build, the API runs alone.
- LiDAR job errors now include the first unit's cause.
- Checked: `tsc --noEmit` clean; served from `cad-cli serve` on PostgreSQL and screenshotted in headless Chrome (full table and a search), no console errors after adding a favicon. 60 tests pass.

## 2026-12-03 (later): tranche 5, jobs, API and CLI parity

Done:
- `CadData.Commands`: every step (`nar`, `odb`, `footprints`, `lidar`, `manifest`) as `runStep :: Env -> StepRequest -> IO (Either Text Text)`. `StepRequest` (step, out, units, provinces, zip) has JSON instances and doubles as the job payload. The CLI, the workers and the API all call it, so they cannot drift apart.
- `CadData.Jobs`: the durable queue in `cad.job` (new `result` column). `claimNext` uses `UPDATE ... WHERE id = (SELECT ... FOR UPDATE SKIP LOCKED) RETURNING`; `finishJob`; `requeueRunning` at startup; `runWorkers` (`forConcurrently_`, a `TVar` of running jobs; an exception fails the job, never the worker; `--drain` stops on an empty queue).
- `CadData.Server` (Yesod, no sessions): `GET /api/units`, `GET /api/units/#Text` (with NAR bbox), `GET|POST /api/jobs`, `GET /api/jobs/#Int64`, `GET /api/manifest.csv`.
- `cad-cli`: `jobs enqueue <step> ...`, `jobs list`, `jobs work [--workers N] [--drain]`, `serve [--settings config/settings.yml] [--port] [--workers] [--out]` (API and workers in one process). `config/settings.yml` holds port, workers and out; the database always comes from `--database`/`$CAD_DATABASE_URL`. Every database command now runs `setupDb` first. `-threaded` on `cad-cli`.
- Tests (60 pass): jobs run to done or failed with stored outcomes; 6 concurrent claimers over 30 jobs never share one; jobs left running are requeued; the API over HTTP (units with NAR counts, bbox, 404, job POST 201 and GET, 400 on a bad step, manifest).
- Live check: `serve` on PostgreSQL, a NAR job POSTed for Toronto and Ottawa on the synthetic zip, run by a worker (933,335 addresses), and the counts visible in `/api/units/R002` and the manifest.

`CadData.Globals` from the plan was not needed: settings are read once and passed in `Env`/`App`; the only shared mutable state is the running-jobs `TVar`.

## 2026-12-03 (later): ODB v3 footprints through a GDAL FFI (tranche 4)

Done:
- `cbits/cad_gdal.{c,h}`: a small C shim over GDAL/OGR. It opens any GDAL path (including `/vsizip/`), applies an OGR SQL attribute filter to the first layer, and returns each feature with its geometry reprojected to EPSG:4326 (traditional lon/lat order) as GeoJSON text and its attributes as strings. GDAL errors are captured into the result rather than printed.
- `CadData.Gdal.FFI` (`capi` imports) and `CadData.Gdal.foldVector`: a bracketed fold that always closes the dataset and returns failures as `GdalError` values.
- `CadData.Source.Odb` and `cad-cli odb --out DIR [--units] [--prov]`: ODB v3 zips per province (`ODB_v3_<PROV>.zip`; Ontario `_1` to `_3`, Québec `_1` and `_2`; none for Nunavut), confirmed from StatCan's ODB page and a published download list. Features are read through `/vsizip/` with `csduid IN (...)` for the units' CSDs (first unit wins) and written to `footprints_odb.geojsonl` with every ODB attribute (".." placeholders kept). Each unit always gets a file; counts are merged into `odb_stats.json`; units with 0 buildings are logged for the Microsoft fallback. Local `<out>/raw/ODB_v3_*.zip` files are used when present, otherwise they are downloaded through the cache. With a database, the run is recorded (`footprints_odb`, source `odb`, release `v3`).
- Build: `c-sources`, `include-dirs` and `pkg-config-dependencies: gdal` in `package.yaml`. On the Mac this needs `brew install gdal pkg-config`.
- Tests (56 pass, plus 3 database tests pending without `CAD_TEST_DATABASE_URL`): EPSG:3347 to lon/lat through GDAL matches the Toronto PROJ fixture within 2e-6 degrees; filter, nulls, a missing dataset as an error value, and the zipped split with first-unit-wins. Test zips now carry real CRC-32s, because GDAL checks them.

Deferred:
- Loading footprints into PostGIS (`cad.footprint`) is waiting on open question 1 (where PostgreSQL runs). PostGIS is not needed for the files. When it is, `ogr2ogr` or a COPY of the GeoJSON lines will do.
- The Référentiel québécois sur les bâtiments for Québec units.
- A CRC-32 check in `CadData.Archive.Zip` (GDAL checks CRCs; our reader does not yet).

## 2026-12-03 (later): manifest; synthetic NAR parity rerun

Done:
- `CadData.Manifest` and `cad-cli manifest --out DIR`: `manifest.csv` with the prototype's columns for every registry unit (counts from `nar_stats.json`, `footprint_stats.json`, `lidar_stats.json`; "Ready for P2" when all three are nonzero). Byte-identical to the prototype's manifest for all 369 rows on the synthetic outputs.
- With this, every step of `cad_fetch.py` (nar, footprints, lidar index, manifest) has a Haskell equivalent. LiDAR COG download is the only prototype option not ported.
- Rerun of NAR parity: the first synthetic address files were one column short, so `BU_USE` was empty in both implementations (they agreed, but residential counts and the BG_X/BG_Y fallback went untested). With the generator fixed: byte-identical outputs again, residential 233,334 of 466,668 for Toronto, about 4,800 addresses per unit placed through the Lambert fallback, `no_coords` 0, `nar-compare` PASS for all five units.

## 2026-12-03 (later): Microsoft footprints (tranche 4, first part)

Done:
- `CadData.Source.Microsoft` and `cad-cli footprints --out DIR [--units] [--prov]`: the prototype's footprints step in Haskell, reading each province's zip with `CadData.Archive.Zip` (no GDAL needed for this source). Lines are stripped of whitespace and trailing commas, parsed with aeson, and assigned to every unit whose NAR box, padded by 0.005 degrees, contains the vertex mean. Each unit always gets a file. `<out>/raw/MS_<Name>.zip` is used when present (as the prototype leaves it); otherwise it is downloaded through the cache and linked there. Counts are merged into `footprint_stats.json`, including zeros (the prototype writes only units with matches). With a database, the run is recorded (`footprints_microsoft`, source `microsoft`, release `canadian-buildings-v2`).
- Parity on synthetic data: a 1.5M-feature Ontario file in Microsoft's one-feature-per-line layout. For five units the per-unit files are byte-identical to the prototype's (1.21M assignments), and the stats are equal. Memory stays flat (0.7 MB maximum residency); 13 s against the prototype's 8 s, because aeson parses each line in full.
- 51 tests pass.

Next in tranche 4: ODB v3 via the GDAL FFI. It needs the ODB v3 province GeoPackage URLs confirmed, plus PostGIS (`cad.footprint`).

## 2026-12-03 (later): tranche 3, network sources

Done:
- `CadData.Http`: one TLS manager (proxy from the environment), retries with exponential backoff on 408/429/5xx and transport errors only, `getJson`/`postJson`/`headStatus`, and `download` into a content-addressed cache (`blobs/<sha256>`, `urls/<sha256 of url>`, resumable `partial/*.part` via `Range`; a server that ignores the range restarts the file). Errors carry the cause only.
- `CadData.Source.Nar.Release`: release discovery from the current month back 24 months by HEAD, newest first; the download is linked as `<out>/raw/NAR_<YYYYMM>.zip`, the name the loader takes the release from. `cad-cli nar` downloads when `--zip` is not given (`--cache`, default `data/cache`).
- `CadData.Source.Lidar` and `cad-cli lidar`: STAC search on `hrdem-lidar` per unit, using the bounding boxes in `nar_stats.json`. Follows `next` links (POST with the link's body, or GET when the link says so; at most 200 pages). Writes `lidar_tiles.csv` (prototype columns) and merges `lidar_stats.json`. Units with 0 tiles are logged for satellite blocks. With a database, the run is recorded as `unit_output` rows of kind `lidar_index` (source `hrdem`, release = run date) through the new `CadData.Db.Outputs`.
- Tests: in-process Warp mock server (`test/CadData/MockServer.hs`): cache hit without a request, Range resume, retry on 503, no retry on 404, release discovery and link, STAC paging (POST then GET), index and stats files. 49 tests pass.

Deferred:
- `CadData.Source.EnerGuide`: the yearly per-FSA CSV URLs have not been confirmed, and the newer data (October 2021 to present) is still Lindsay's open NRCan request. Build it once the files or URLs are in hand.
- LiDAR COG download (`--download` in the prototype): deferred until a unit needs the rasters; `download` already handles large files.

Not verified: real StatCan and NRCan hosts (blocked by this sandbox's proxy; both commands fail cleanly after retries). First real run: `cad-cli nar` (no `--zip`), then `cad-cli lidar`, on the Mac.

## 2026-12-03 (later): tranche 2, persistence

Done:
- `config/models/cad.persistentmodels`: owned tables `unit`, `unit_csd`, `source`, `run`, `unit_output`, `nar_unit_stats`, `job` in schema `cad` (no foreign tables yet). `CadData.Db.Models` turns `FieldSelectors` back on for Persistent's generated code.
- `CadData.Db`: pool (`withDb`, exceptions to `DbError`, async rethrown); `runDb` sets `search_path` to `cad, public` per transaction; `setupDb` creates the schema, migrates and conditions (idempotent).
- `CadData.Db.Conditioning`: versioned SQL functions `cad.cad_latest_nar_v1()` and `cad.cad_unit_bbox_v1(text)` (create-or-replace at startup), with typed wrappers `latestNar` and `unitBBox`.
- `CadData.Db.Registry` (`importUnits` upsert with CSD lists replaced, `listUnits`) and `CadData.Db.Nar` (`recordNarRun`: source release, run, per-unit output and stats; refuses units not imported).
- `cad-cli` gains global `--database` (default `$CAD_DATABASE_URL`) and `--registry`, plus `db setup`, `registry import`, `registry list`. `nar` records the run when a database is given.
- `test/CadData/DbSpec.hs`: runs only when `CAD_TEST_DATABASE_URL` is set (drops schema `cad`). Passed against local PostgreSQL 16.
- Fixed: CLI output and the compare report are always UTF-8 (unit names like Québec City and Lévis broke under a C locale).

Checked end to end: `db setup`, `registry import` (369 units, 574 CSDs; a second import updates all 369 and inserts none), `nar` on the synthetic zip recording to the database, `registry list` showing the NAR counts per unit, `cad_unit_bbox_v1('R002')`.

Open question 1 (where PostgreSQL runs) still decides where `CAD_DATABASE_URL` points for real runs. Any PostgreSQL 14+ will do; PostGIS is not needed until tranche 4.

## 2026-12-03: NAR address loader built and verified on synthetic data

Done:
- `CadData.Registry.{Types,Parse}`: `config/units.csv` read as UTF-8 regardless of locale (quoted names, BOM, CRLF), first-unit-wins CSD map, `--units` selection (unknown IDs are an error), prototype-identical folder names.
- `CadData.Archive.Zip`: streaming ZIP reader (central directory, stored and deflate, ZIP64) on `zlib` and `binary`. Replaces the planned `zip` package: no bzip2/zstd C dependency, and it could be built here. No CRC check yet.
- `CadData.Source.Nar.{Types,Row,Ingest}`: the two-pass `LOC_GUID` join. GUIDs are packed into two `Word64`s (case kept, so keys compare exactly like strings). CSV in and out follows Python's `csv` defaults (quoting, stray quotes, quoted newlines, CRLF, invalid UTF-8 as U+FFFD). Coordinates come from the location, else from the address row's `BG_LATITUDE`/`BG_LONGITUDE`, else from `BG_X`/`BG_Y` through `CadData.Geo.Lambert` (`%.7f`). `nar_stats.json` is merged across runs. One difference: `no_coords` is always written, where the prototype omits it when it is 0.
- `CadData.Source.Nar.Compare` and `cad-cli nar-compare`: the exit test (stats, `ADDR_GUID` sets, coordinates within 1e-6), one unit in memory at a time.
- `cad-cli nar --zip --out [--units] [--prov] [--registry]`; `-rtsopts` so `+RTS -s` reports memory.
- `scripts/exit-test.sh`: the full exit test on the 15 client units, one command on the Mac.
- `scripts/gocompat.sh`: build with Ubuntu's GHC 9.4.7 and `libghc-*` packages, for sandboxes that cannot reach Stackage. It rewrites the generated `.cabal` to GHC2021 plus the GHC2024 extensions and relaxes the `base` bound. Code is kept valid for both 9.4 and 9.12 (no `foldl'` from Prelude, no record fields on sum types).
- First compiled build of the repository: everything compiles with `-Wall -Werror` on GHC 9.4.7; 37 hspec/Hedgehog tests pass. Fixed on the way: partial record fields on error types (now positional constructors), a defaulting warning, and locale-dependent reading of `units.csv`.

Verified on synthetic data (generator not committed): an Ontario-scale NAR zip in the real 2026 layout (6M locations in 2 parts, 7M addresses in 3 parts, BOM, 1 in 97 locations without coordinates, quoted street names). Run against the Python prototype (`cad_fetch.py` from Drive, sha256 4ac3b268…) for the same five registry units (R002, R003, R004, R007, R008):
- All five `addresses_nar.csv` files are byte-identical to the prototype's, from both the deflated and the stored zip; stats and bounding boxes are equal; `nar-compare` passes.
- Speed and memory: 21 s for 7M address rows, 612 MB maximum residency with 2.4M target locations (the prototype took 45 s). `nar-compare` took 15 s at 382 MB.
- First-unit-wins confirmed: Brampton (R009) gets no addresses because Peel (R004) lists CSD 3521010 first, as in the prototype.

Not done (blocked):
- Real-data exit test: the NAR zip and prototype output are on James's Mac, and this session could not get access to `~/Projects/cad-data-2027`. Run `scripts/exit-test.sh` on the Mac (Stack and GHCup are installed there). If it passes, retire the Python as the plan says.
- GHC 9.12 build: not run (no Stackage from here). Expect at most small `-Werror` fixes.

## 2026-11-30 (decision): Haskell address loader first, then retire Python

James: prioritise the Haskell NAR address loader (parts of tranches 1 and 3), run it on the same 15 units and compare with the prototype output, then delete the Python fetcher from Drive and the Mac. Exit test is in the implementation plan under "Priority". Work moves to a local Claude Code session on James's Mac (`~/Projects/cad-data`), where Stack can download GHC 9.12.4.

## 2026-11-30 (later): real NAR layout, top-15 addresses extracted

Findings from the June 2026 NAR zip (on James's Mac, `~/Projects/cad-data-2027/cad2027/raw/NAR_202606.zip`, 1.67 GB):
- `Locations/Location_<prov>[_part_n].csv`: `LOC_GUID, CSD_CODE, FED_*, ER_*, BG_LATITUDE, BG_LONGITUDE, BF_REPPOINT_LATITUDE, BF_REPPOINT_LONGITUDE`.
- `Addresses/Address_<prov>[_part_n].csv`: `LOC_GUID, ADDR_GUID, APT_NO_LABEL, CIVIC_NO, ..., PROV_CODE, CSD_ENG_NAME, ..., MAIL_POSTAL_CODE, BG_DLS_*, BG_X, BG_Y, BF_REPPOINT_X, BF_REPPOINT_Y, BU_N_CIVIC_ADD, BU_USE`. **No `CSD_CODE`.**
- So tranche 1 must join addresses to locations on `LOC_GUID` to assign a unit; `BG_X`/`BG_Y` (EPSG:3347) is only the fallback when the location has no latitude/longitude. Files are split per province code, so ingestion can run per province.
- Some files are not valid UTF-8 (decode with replacement or as Latin-1 per field).
- 0.1% to 10% of a city's addresses have no building coordinates anywhere (Edmonton 47,391 of 467,472). `BF_REPPOINT_*` is a candidate fallback; not yet checked.

Extracted with the Python prototype (interim, outside this repository) for the 15 largest client cities: 6,908,527 addresses, 3.92M buildings. Per-unit CSVs and `nar_stats.json` are in `~/Projects/cad-data-2027/cad2027/` on James's Mac (1.3 GB, not in git).

Build environment: the Linux shell attached to James's Mac also blocks downloads.haskell.org, Hackage and Stackage (GitHub reachable). Tranche 0 is still unbuilt; run `scripts/gotest.sh` from macOS Terminal.

## 2026-11-30: tranche 0 scaffold

Done:
- Pinned `nightly-2026-11-30` (GHC 9.12.4). Checked against `commercialhaskell/stackage-snapshots`: no LTS ships GHC 9.12 yet (lts-24.0 is GHC 9.10.2). The snapshot has yesod 1.6.2.3, persistent-postgresql 2.14.3.0, esqueleto 3.6.0.3, megaparsec 9.8.3, hedgehog 1.7, hspec 2.11.18, hspec-hedgehog 0.3.0.0, zip 2.2.2, http-conduit 2.3.9.1, async 2.2.6, lens 5.3.6. It has no GDAL binding, hence the FFI plan.
- `CadData.Geo.Lambert` ported from the Python prototype's converter. That converter matched PROJ to under 1e-8 m on seven Canadian cities. The Haskell version is the same formulas, with fixtures taken from PROJ output.
- `config/units.csv` copied from Drive › 0.0 2027 CAD Data (369 units).

Not verified:
- **Nothing in this tranche has been compiled.** The cloud workspace used for this session cannot reach Hackage, Stackage or the GHC download servers. First action next session: `scripts/gotest.sh` on a machine with Stack, then fix anything `-Werror` flags.

Carried over from the prototype (see proposal):
- NAR coordinates are EPSG:3347 `BG_X`/`BG_Y`; the prototype originally assumed latitude/longitude and would have produced empty bounding boxes.
- NAR June 2026 Toronto offset of about 18 m (reported against CSD 3520005).
- `BU_USE` residential codes unverified.

Decisions:
- Separate repository, because `lightspark-platform`'s `AGENTS.md` excludes HomeIQ code, jobs and routes.
- Repository is public: no downloaded data, credentials or Lightspark-held audits are committed.
