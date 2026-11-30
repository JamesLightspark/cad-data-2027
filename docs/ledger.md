# Development ledger: cad-data

One entry per working session, newest first. Tracks [implementation-plan.md](implementation-plan.md) 1:1: what was done, what was deferred, and what the next session must know.

## Status by tranche

| Tranche | State | Built and tested |
| --- | --- | --- |
| 0. Scaffold | Written | No: needs a GHC 9.12 machine |
| 1. Pure core | Not started | |
| 2. Persistence | Not started | |
| 3. Network sources | Not started | |
| 4. Footprints (GDAL FFI) | Not started | |
| 5. Jobs, server, CLI | Not started | |
| 6. Status client | Not started | |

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
