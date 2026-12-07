# cad-data

Canada-wide address, building footprint, LiDAR and EnerGuide data gathering for HomeIQ, written in Haskell (GHC 9.12, Stack, Yesod, Persistent on PostgreSQL).

Status: tranches 0 to 5 built (NAR, ODB, Microsoft, LiDAR, manifest, PostgreSQL store, job queue, JSON API); verified on synthetic data, real-data exit test next. See [docs/ledger.md](docs/ledger.md).

- [Proposal](docs/proposal.md): what this builds and why
- [Implementation plan](docs/implementation-plan.md): tranches in build order
- [Ledger](docs/ledger.md): progress, deferrals and unverified work
- [Conventions](AGENTS.md)

## Build

Requires [Stack](https://docs.haskellstack.org/) and GDAL with pkg-config (macOS: `brew install gdal pkg-config`; Ubuntu: `apt install libgdal-dev pkg-config`). GHC 9.12.4 is installed by Stack from the pinned snapshot.

```sh
scripts/gotest.sh     # build and run the test suite
scripts/goghci.sh     # GHCi on the library and tests
scripts/exit-test.sh  # NAR loader vs the Python prototype, 15 client units
scripts/gocompat.sh   # fallback build on Ubuntu's GHC 9.4 (no Stackage needed)
```

## Usage

```sh
# Everything for a set of units, in process order (phases 1-7), continuing past failed steps
stack exec -- cad-cli pipeline --out data/cad2027 --units R001,R002,R003 [--zip raw/NAR_202606.zip]

# Or step by step:

# Addresses per unit: newest NAR release downloaded and cached (or --zip a local one);
# per-province runs merge into nar_stats.json
stack exec -- cad-cli nar --out data/cad2027 --units R001,R002 [--prov AB,ON] [--zip raw/NAR_202606.zip]

# ODB v3 building footprints per unit, by CSD (preferred source)
stack exec -- cad-cli odb --out data/cad2027 --units R001,R002

# Microsoft building footprints per unit (fallback source; uses the NAR bounding boxes)
stack exec -- cad-cli footprints --out data/cad2027 --units R001,R002

# HRDEM LiDAR tile index per unit (uses the NAR bounding boxes)
stack exec -- cad-cli lidar --out data/cad2027 --units R001,R002

# manifest.csv for the registry sheet (counts from every step)
stack exec -- cad-cli manifest --out data/cad2027

# Database (PostgreSQL; schema "cad"): registry and run history
export CAD_DATABASE_URL="host=localhost dbname=cad user=cad"
stack exec -- cad-cli db setup
stack exec -- cad-cli registry import          # config/units.csv
stack exec -- cad-cli registry list            # units with their latest NAR counts

# Jobs and API (PostgreSQL): queue steps, run workers, or serve the JSON API with workers
stack exec -- cad-cli jobs enqueue nar --out data/cad2027 --units R001,R002
stack exec -- cad-cli jobs work --workers 2 --drain
(cd web && npm install && npm run build)  # status page, served at / by cad-cli serve
stack exec -- cad-cli serve            # config/settings.yml: port 3000, 2 workers
#   GET /api/units, /api/units/R001, /api/jobs, /api/jobs/1, /api/manifest.csv
#   POST /api/jobs  {"step":"nar","out":"data/cad2027","units":["R001"]}

# Compare two output folders unit by unit (exit test)
stack exec -- cad-cli nar-compare --ours data/cad2027 --theirs ~/Projects/cad-data-2027/cad2027 --units R001,R002
```

## Data sources

| Input | Source |
| --- | --- |
| Addresses | [StatCan National Address Register](https://www150.statcan.gc.ca/n1/pub/46-26-0002/462600022022001-eng.htm), June 2026 release |
| Footprints | [StatCan Open Database of Buildings v3.0](https://www150.statcan.gc.ca/n1/pub/34-26-0001/342600012018001-eng.htm); [Microsoft Canadian Building Footprints](https://github.com/microsoft/CanadianBuildingFootprints) as fallback |
| LiDAR | [NRCan HRDEM](https://open.canada.ca/data/en/dataset/957782bf-847c-4644-a757-e383c0057995) via the datacube STAC API |
| Audits | [NRCan EnerGuide Rating System open data](https://open.canada.ca/data/en/dataset/0a7619fd-2ffe-44b5-9027-3dfcec0866fd) |

`config/units.csv` lists the 369 registry units (municipalities and regions) with their StatCan CSD codes. The master registry is the HomeIQ City Registry Google Sheet.
