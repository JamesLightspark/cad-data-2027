# Proposal: cad-data, Canada-wide data gathering for HomeIQ

Status: proposed, 30 Nov 2026. Owner: James Riley. Implementation plan: [implementation-plan.md](implementation-plan.md). Ledger: [ledger.md](ledger.md).

## Problem

HomeIQ models about 28% of Canada's dwellings. Adding the missing client cities and every municipality with 5,000+ dwellings is blocked less by modelling than by gathering each city's inputs by hand: addresses, building footprints, LiDAR and EnerGuide training audits. The [automation plan](https://docs.google.com/document/d/1lEVNydIYqehXffHEtVHhSoR95CmGjnXn/edit) and the [HomeIQ City Registry](https://docs.google.com/spreadsheets/d/1rQa8J8lSB2dz0FYxYL3i-v-2EJ6EkFKdC5PSlGdmtUc/edit) define the target: 369 registry units in five waves.

A Python prototype (`cad_fetch.py`, in Drive) proved the national sources work. This project replaces it with a Haskell application that follows the [Haskell bootstrap conventions](conventions/haskell-bootstrap.md): GHC 9.12, Stack and hpack, Yesod, Persistent on PostgreSQL, no other scripting languages.

## Why a separate repository

The Yesod platform (`lightspark-platform`, mirrored as `JamesLightspark/engage2.0`) excludes HomeIQ code, jobs and routes by its own `AGENTS.md`. Data gathering is HomeIQ input, so it lives here. It follows the same stack and conventions, so its modules or its database can be adopted by the platform later.

## Scope

In scope, per registry unit (a municipality or region, identified by StatCan CSD codes):

| Input | Primary source | Fallback |
| --- | --- | --- |
| Addresses with coordinates | StatCan National Address Register, June 2026 release (`202606.zip`) | none needed: national coverage |
| Building footprints | StatCan Open Database of Buildings v3.0 (municipal and provincial files, tagged by CSD) | Microsoft Canadian Building Footprints v2; Québec Référentiel québécois sur les bâtiments for Québec |
| LiDAR terrain and surface | NRCan HRDEM via the datacube STAC API (1 m COG DTM/DSM) | flag for satellite blocks when no project covers the unit |
| EnerGuide training audits | NRCan EnerGuide Rating System open data (FSA level, 2004 to mid-2026) | Lightspark's address-level extract (to Oct 2021), loaded separately |

Out of scope: the HomeIQ model itself (phases 2 to 11), writing to HomeDat, and editing the Google Sheet registry. This system exports a manifest that updates the sheet.

## Design

One Haskell package, `cad-data`, with:

- **A library** holding all logic. Components live in subdirectories with their own types modules: `CadData.Geo` (projections, bounding boxes), `CadData.Registry`, `CadData.Source.Nar`, `CadData.Source.Odb`, `CadData.Source.Microsoft`, `CadData.Source.Lidar`, `CadData.Source.EnerGuide`, `CadData.Jobs`, `CadData.Db`.
- **A Yesod server** (`cad-data`) exposing JSON endpoints for every operation: list units and their phase status, start a job for a source and a set of units, read job progress, download a unit's files, export the manifest.
- **A command-line tool** (`cad-cli`) driving the same operations for command and control, so nothing needs a browser or a script.
- **PostgreSQL with PostGIS.** The owned schema `cad` (units, CSD codes, sources, runs, per-unit outputs, jobs) is migrated by Persistent. Foreign databases, HomeDat and DigitalAudit included, are read-only and never migrated. Complex spatial queries live in versioned SQL functions created idempotently at startup by a database conditioning module.
- **A durable job queue** in PostgreSQL, run by a worker pool built on `async` and STM. Every run writes new versioned output and never overwrites earlier output.
- **A Vite/TypeScript status client** served by Yesod, added last.

Key technical choices:

- **NAR streaming.** The 1.7 GB zip is read entry by entry with the `zip` package's conduit interface. Address rows are filtered by `CSD_CODE` against the registry, and `BG_X`/`BG_Y` are converted from EPSG:3347 in pure Haskell (`CadData.Geo.Lambert`). No PROJ dependency.
- **Footprints through GDAL's C API via FFI.** The snapshot has no maintained GDAL binding, and GDAL already reads GeoPackage and GeoJSON and writes PostGIS. A small binding covers only open, layer iteration with an attribute filter (`csduid IN (...)`), and feature copy.
- **LiDAR via STAC.** `http-conduit` and `aeson` query `hrdem-lidar` per unit bounding box, store the item index (project, year, asset URLs), and download COGs only when asked.
- **Errors as values.** Every source step returns `Either` with a typed error per source, so one failed unit is recorded on its row and the run continues.

## Data-quality rules carried over from the prototype

- NAR June 2026: all City of Toronto coordinates are offset by about 18 m. The pipeline records it and applies no correction until it is confirmed.
- The NAR `BU_USE` codes treated as residential (1, 2) are unverified until checked against the user guide.
- LiDAR coverage is a project-bounding-box check, not tile-level. Tile-level coverage comes from the STAC asset footprints in tranche 3.

## Risks

| Risk | Mitigation |
| --- | --- |
| Build environment: GHC 9.12 and Hackage are unreachable from the cloud workspace used to write this | Build and test on a developer machine or CI; the ledger records which tranches have been built |
| GDAL FFI adds native build requirements | Same GDAL already required by `lightspark-platform`; binding kept minimal |
| Repository is public | Code and public-source configuration only; no downloaded data, credentials or Lightspark-held audits in git |
| Source URLs change (NAR releases, ODB versions) | Source catalogue in the database, not hard-coded; release discovery tries newest first |

## Decision requested

Approve this proposal so the implementation plan's tranches can start. Open questions are listed in the plan.
