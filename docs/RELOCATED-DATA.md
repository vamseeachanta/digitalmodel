# Relocated Data — Heavy-Binary Index & Canonical Share Paths

## What & Why

On **2026-03-24** this repository was slimmed from **~17 GB to ~4.7 GB** working
tree. Heavy binaries were **relocated out of git** onto the team's *ace* data
share, recorded authoritatively in the share-side `RELOCATION-LOG.md`. YAML
configs, input decks, and code **stayed in-repo as the source of truth** — only
large, regenerable, or archival binaries moved.

| What moved | Size | Count | New home (share-relative) |
|---|---|---|---|
| PDFs (literature) | 2.3 GB | 880 files | `digitalmodel/docs/<domain>/literature/` |
| Excel workbooks | 57 MB | 117 files | `docs/<domain>/data/` + `_project-data/` |
| OrcaFlex `.sim` | 864 MB | 77 files | mirrors repo structure under the share |
| Heavy binaries (`.dxf`, `.gz`, QTF-class) | — | — | `docs/<domain>/data/` |
| `htmlcov/` coverage | — | — | **deleted** (regenerable, not relocated) |

## Where The Data Lives — Canonical Paths

Relocated-data paths are share-relative. Set `ACE_DATA_ROOT` to the data share
mounted on the current machine. The same reference resolves through the
local disk on the file server and the NFS mount on a workstation.

For example, use `${ACE_DATA_ROOT}/digitalmodel/docs/openfoam/data/`.

**Full machine-readable index:** `digitalmodel/INDEX.md` on the share, plus the
share-root `INDEX.md`.

## Known Key Datasets (share-relative)

| Dataset | Path | Notes |
|---|---|---|
| OpenFOAM Wigley hull | `digitalmodel/docs/openfoam/data/case_studies/wigleHull_LTS/wigleyHull_LTS.tar.gz` | ~70 MB |
| QGIS bathymetry | `digitalmodel/docs/qgis/data/project1/inputs/combined_bathymetry.dxf` | ~38 MB |
| Mooring-tension `.sim` | `digitalmodel/tests/solvers/orcaflex/mooring-tension-iteration/fsts-l015-test-cases/run_files/sim/*.sim` | OrcaFlex run files |
| AQWA / OrcaFlex / OrcaWave data trees | `digitalmodel/docs/{aqwa,orcaflex,orcawave}/...` | per-domain `data/` |
| Reference snapshots | `digitalmodel/tests/{baseline_results,optimized_results}` | **NOT regenerable** |

> The AQWA multibody QTF set at `docs/domains/orcaflex/aqwa/to_orcaflex/multibody_test1/input/`
> stayed in the repo after the March slim. It now lives in the content store and is listed in
> `data/MANIFEST.tsv`; see "Store-held payloads" below.

## History & Provenance

- **Pre-slim history** was preserved on an `archive/pre-slim` branch pushed to
  GitHub on 2026-03-24. That branch is **currently MISSING from origin** —
  flagged for investigation.
- **Stale local branches** — four July-2025 branches
  (`docs-organization-ai-friendly`, `feature-36_raos`,
  `feature/82_parallel_process`, `git-repository-optimization`) were assessed on
  2026-06-04 and **deleted without archive** per owner decision. Every theme was
  superseded on `main`: git-tooling scripts byte-identical; RAO and parallel-OPP
  work evolved in `marine_ops` / signal-analysis; docs migration landed. Their
  only unique content was July-2025 revisions of `fsts_lngc` pretension `.sim`
  files, judged expendable (current sets live on the share).
- **Guard-rail rule:** never re-commit relocated binaries to this repo.
  `.gitattributes` guard-rails are in place to prevent this.

## Store-held payloads

Since October 2026 some large files that used to be tracked here sit in the content
store. Each one has a row in `data/MANIFEST.tsv` giving its path, size, SHA-256 and store
identifier. The files are ignored by Git. Restore one with
`python scripts/data/fetch.py <path or glob>`. It is copied from `ACE_DATA_ROOT` or
`ACE_DATA_REMOTE`, and a file is kept only when its size and digest match its row.

The legacy rangegraph CSVs in
`docs/domains/orcaflex/pipeline/installation/floating/24in_pipeline/monolithic/postproc/rangegraphs/`
and
`docs/domains/orcaflex/pipeline/installation/floating/24in_pipeline/monolithic/postproc/rangegraphs_env_case/`
are retained by digest in `data/MANIFEST.tsv`. Current exporters do not regenerate them. These are earlier run
outputs, saved one file per case directly in the folder. Today `generate_html_report.py` and
`generate_env_case_report.py` write a subfolder for each simulation, with one
`<line>_rangegraph.csv` per line. Rerunning them adds new files and leaves the
manifest-listed files unchanged.
