# Development ledger: cad-data

One entry per working session, newest first. Tracks [implementation-plan.md](implementation-plan.md) 1:1: what was done, what was deferred, and what the next session must know.

## Status by tranche

| Tranche | State | Built and tested |
| --- | --- | --- |
| 0. Scaffold | Written | No: needs a GHC 9.12 machine |
| Priority: NAR address loader | Next (decided 30 Nov) | |
| 1. Pure core | Not started | |
| 2. Persistence | Not started | |
| 3. Network sources | Not started | |
| 4. Footprints (GDAL FFI) | Not started | |
| 5. Jobs, server, CLI | Not started | |
| 6. Status client | Not started | |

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
