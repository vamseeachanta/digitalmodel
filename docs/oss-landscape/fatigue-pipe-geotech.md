# Open-source landscape: fatigue, pipelines, risers and geotechnics

Scout batch c136, 22 December 2026. Scope: S-N fatigue and damage counting,
free span, pile capacity, wall thickness and collapse checks.

## Answer

1. **ADD fatpack (ISC) as an optional cross-check backend for rainflow counting
   and bilinear S-N damage.** The pilot reproduces the hand-derived ASTM E1049
   Fig. 6 cycle table exactly (0 contract violations) and gives the same cycle
   table as `digitalmodel.fatigue.rainflow_count` on a seeded 100 000-point
   history. It does not replace pyLife: its bilinear curve cannot hold both
   tabulated DNV-RP-C203 intercepts (see the pilot).
2. **ADD openpile (GPL-3.0) through a subprocess adapter** for PISA monopile
   models (Dunkirk sand, Cowden clay) and to bring the existing in-process
   cross-check into line with the licence rule.
3. **ADD pygef (MIT) as an optional CPT reader** feeding `geotechnical/cpt.py`
   and CPT-based pile capacity.

pyLife, rainflow and pint are already dependencies and stay. No maintained
open-source code for free span (DNV-RP-F105), on-bottom stability
(DNV-RP-F109) or pipeline wall thickness and collapse (DNV-ST-F101,
API RP 1111) was found; the in-house modules remain the only implementation.

## 1. What this repository already does

- `src/digitalmodel/fatigue/`: DNV-RP-C203 S-N tables (`c203_sn_tables.py`) on
  pyLife `WoehlerCurve`, Miner damage (`damage.py`), rainflow via pyLife
  `FourPointDetector` (`rainflow.py`), spectral methods (Dirlik,
  Benasciutti-Tovo), crack growth, SCFs, hot-spot stress, multiaxial checks.
- `fatigue/counting_contract.py`: contract and registry for seven rainflow
  paths, including one that delegates to the PyPI `rainflow` package.
- `structural/fatigue/`, `structural/fatigue_apps/`, `riser_fatigue/`,
  `mooring_fatigue/`, `spectral_fatigue/`: domain fatigue workflows.
- `subsea/pipeline/free_span/`: allowable span length, jumper modes, bilinear
  S-N for span fatigue. `span_rectification.py` for span correction.
- `subsea/on_bottom_stability/`: DNV-RP-F109 and simplified stability checks.
- `subsea/pipeline/`: lateral, upheaval and thermal buckling, pressure
  containment, propagating buckle, reliability.
- `structural/analysis/wall_thickness_codes/`: DNV-ST-F101, DNV-ST-F201,
  API RP 1111, API RP 2RD/STD 2RD, ASME B31.4/B31.8, ISO 13623, PD 8010-2.
- `geotechnical/`: axial pile capacity (`piles.py`, `pile_capacity.py`), p-y
  curves and a Winkler solver (`py_curves.py`), drivability, CPT, anchors,
  mudmats, scour, slope stability, spudcans.
- `geotechnical/crosscheck.py`: lazy in-process cross-check adapters for
  openpile 1.0.3 and groundhog 0.15.0 (tests run only with both installed).
- Tests: `tests/fatigue/` (about 60 files, including C203 hand values and the
  counting contract), `tests/geotechnical/`, `tests/test_wall_thickness*.py`.
- Units: `src/digitalmodel/units.py` already uses pint.

## 2. Candidates

| Name | URL | Licence (SPDX) | Activity (22 Dec 2026) | Language / API | Validation evidence | Plug-in route | Replaces or adds |
|---|---|---|---|---|---|---|---|
| pyLife | https://github.com/boschresearch/pylife | Apache-2.0 | 2.3.1, 28 Apr 2026; no release in last 6 months; 208 stars, 1 636 commits | Python, pandas accessors | Unit tests; used here against C203 hand values | Already a dependency | Already adopted (S-N, rainflow) |
| rainflow | https://pypi.org/project/rainflow/ | MIT | 3.3.0, 24 Nov 2026 | Python | ASTM E1049 example in tests; conforms to the repository counting contract | Already a dependency | Already adopted (one counting path) |
| pint | https://github.com/hgrecco/pint | BSD-3-Clause | 0.26.2, 19 Oct 2026; 5 releases in last 6 months | Python | Large test suite | Already a dependency | Already adopted (units) |
| fatpack | https://github.com/Gunnstein/fatpack | ISC | 0.8.3, 21 Dec 2026; 3 releases in last 6 months; 160 stars, 77 commits | Python, numpy only | Unit tests; pilot below | Optional adapter (`scripts/oss_pilots/`) | Adds a second, independent rainflow core and endurance-curve cross-check; mean-stress corrections (Goodman, Walker, SWT) |
| py-fatigue | https://github.com/OWI-Lab/py_fatigue | GPL-3.0-only | 3.1.0, 1 Dec 2026; 6 releases in last 6 months; 31 stars | Python with Rust kernels | CI tests; no published benchmark found | Subprocess only (GPL) | Paris/Walker/NASGRO crack growth cross-check for `fatigue/crack_growth.py` |
| ffpack | https://github.com/dpzhuX/ffpack | GPL-3.0 | 0.3.3, May 2023 | Python | Unit tests | Subprocess only | Nothing new; inactive |
| fatiguepy | https://github.com/thiagonds65/fatiguepy | MIT | 2.3.2, Aug 2021 | Python | Paper examples | Dependency | Spectral methods already in-house; inactive |
| openpile | https://github.com/TchilDill/openpile | GPL-3.0 (PyPI classifiers; README badge says LGPL) | 1.0.3, 25 May 2026; 42 stars, 594 commits | Python, pydantic, numba, `numpy<2` | Tests and coverage CI; already cross-checked here for API clay | Subprocess adapter | Adds PISA (Dunkirk sand, Cowden clay, custom PISA), Reese weak rock, API sand/clay axial t-z |
| groundhog | https://github.com/snakesonabrain/groundhog | GPL-3.0 | 0.15.0, 19 Sep 2025; no release in last 6 months; 143 stars | Python | Unit-tested functions with parameter validation | Subprocess (existing in-process adapter) | API RP 2GEO shaft and end bearing cross-check, CPT correlations |
| pygef | https://github.com/cemsbv/pygef | MIT | 0.14.2, 4 Dec 2026; 2 releases in last 6 months; 36 stars | Python, polars | Parser tests on GEF and BRO XML samples | Optional adapter | Adds CPT and borehole import (GEF, BRO XML) for `geotechnical/cpt.py` |
| openseespy | https://github.com/zhuminjie/openseespy | Non-SPDX (OpenSees licence, `LICENSE.md`) | 3.8.0.0, Mar 2026 | Python front end to C++ | Extensive literature use | External solver | General nonlinear FE; licence not established as MIT-compatible |
| pipeline.integrity | https://github.com/vb64/pipeline.integrity | MIT | 1.6, Jun 2025 | Python | Not stated | Dependency | Onshore defect-assessment data handling; not free span, stability or collapse |
| unyt | https://github.com/yt-project/unyt | BSD-3-Clause | 3.2.0, Oct 2026 | Python | Tests | Dependency | Duplicate of pint |

Table 1. Candidates and evidence. Activity comes from PyPI release history and
GitHub repository pages read on 22 Dec 2026; commit counts in the last 6
months are not established because the GitHub API was not reachable from the
scouting environment.

Free span, on-bottom stability, wall thickness and collapse: a search of
GitHub, PyPI and vendor sites found commercial tools only (DNV FatFree,
StableLines, PILSS; Penspen bundles). No open-source package with
verification cases against DNV-RP-F105, DNV-RP-F109 or DNV-ST-F101 was found.

## 3. Scores

Scale 1 (poor) to 5 (best). Licence: 5 = MIT/BSD/Apache/ISC, 4 = LGPL,
2 = GPL usable by subprocess only, 1 = unclear. Effort: 5 = least effort.

| Name | Fit | Maturity | Licence | Validation | Effort | Total | Recommendation |
|---|---:|---:|---:|---:|---:|---:|---|
| pyLife | 5 | 5 | 5 | 4 | 5 | 24 | Already adopted; keep |
| rainflow | 4 | 4 | 5 | 4 | 5 | 22 | Already adopted; keep |
| pint | 4 | 5 | 5 | 4 | 5 | 23 | Already adopted; keep |
| fatpack | 4 | 4 | 5 | 4 | 5 | 22 | **ADD** (optional cross-check) |
| openpile | 4 | 3 | 2 | 3 | 3 | 15 | **ADD** (subprocess adapter) |
| pygef | 3 | 4 | 5 | 3 | 4 | 19 | **ADD** (optional CPT reader) |
| groundhog | 3 | 3 | 2 | 3 | 4 | 15 | WATCH (keep existing cross-check; move to subprocess with openpile) |
| py-fatigue | 3 | 3 | 2 | 2 | 2 | 12 | WATCH (crack-growth cross-check once a benchmark is published) |
| openseespy | 2 | 5 | 1 | 4 | 1 | 13 | SKIP (licence not established as compatible) |
| fatiguepy | 2 | 1 | 5 | 2 | 4 | 14 | SKIP (inactive; duplicates in-house spectral methods) |
| ffpack | 2 | 1 | 2 | 2 | 2 | 9 | SKIP (inactive) |
| pipeline.integrity | 1 | 2 | 5 | 1 | 3 | 12 | SKIP (different problem) |
| unyt | 2 | 4 | 5 | 3 | 2 | 16 | SKIP (pint already adopted) |

Table 2. Scores and recommendations. ADOPT is not recommended for any
candidate: the libraries that would be adopted (pyLife, rainflow, pint) are
already dependencies.

## 4. Pilot: fatpack 0.8.3

Script: `scripts/oss_pilots/fatpack_pilot.py`. Test:
`tests/scripts/test_oss_pilot_fatpack.py` (skips when fatpack is absent).
fatpack is not added to `pyproject.toml`.

Method. `fatpack_cycle_count` runs fatpack's rainflow core
(`find_rainflow_cycles`) on exact turning points and keeps the residue as
half cycles, the convention of `digitalmodel.fatigue.rainflow_count`. The
DNV-RP-C203 (2011) Table 2-1 in-air curve is built as a fatpack
`BiLinearEnduranceCurve` with the knee at 1e7 cycles and the knee stress from
log a1. fatpack's default `find_rainflow_ranges` (64 load classes, residue
closed as full cycles) is reported separately.

| Case | Quantity | digitalmodel | fatpack | Rel. diff | t ours (ms) | t fatpack (ms) |
|---|---|---:|---:|---:|---:|---:|
| E air, 1e7 x 46 MPa (hand 0.920003) | Miner D | 0.920003 | 0.920003 | 7.24e-16 |  |  |
| D air, 100 MPa (hand 1 458 814) | allowable N | 1 456 580 | 1 458 814 | 1.54e-03 |  |  |
| ASTM Fig. 6 history | sum of cycles (0 contract violations) | 4 | 4 | 0 |  |  |
| broadband 1e5 pts, D air | cycle count | 33 280 | 33 280 | 0 | 19.9 | 37.8 |
| broadband 1e5 pts, D air | Miner D, fatpack counts on the digitalmodel curve | 0.00242941 | 0.00242941 | 0 |  |  |
| broadband 1e5 pts, D air | Miner D, fatpack counts and fatpack curve | 0.00242941 | 0.00242568 | 1.53e-03 |  |  |
| broadband 1e5 pts, D air | Miner D, fatpack default (k = 64, full residue) | 0.00242941 | 0.00242985 | 1.82e-04 |  |  |

Table 3. Pilot results. Broadband history: seeded Gaussian, standard
deviation 20 MPa, `numpy.random.default_rng(10)`. Times are the best of three
runs on the scouting sandbox (Python 3.12) and indicate order of magnitude
only.

Findings.

- Counting: fatpack and `rainflow_count` give the same cycle table on both
  histories (sorted ranges agree to 1e-9 MPa; ASTM Fig. 6 table matches the
  hand-derived `CONTRACT_EXACT`). Counting is an independent confirmation, not
  a source of damage difference.
- S-N curve: the 0.153 % damage difference comes from the curve. For class D
  the Table 2-1 log a2 (15.606) is lower than the value rebuilt from the knee
  (15.6067). `digitalmodel.fatigue.sn_curves` lowers the knee cycles so the
  life is never longer than either tabulated segment (#5433); that makes N at
  100 MPa 1 456 580, 0.153 % below the first-segment hand value 1 458 814.
  fatpack's bilinear curve keeps the first segment and therefore gives an
  m2 = 5 segment up to 0.1536 % longer than tabulated. A fatpack-based
  production path would reintroduce the #5433 non-conservatism.
- Load classification: fatpack's default 64-class discretisation and
  full-cycle residue change damage by 0.018 % on this history. Results from
  the default call should not be compared with this repository's numbers
  without stating both conventions.
- Run time: 1e5 samples count in about 20 ms (pyLife) and 38 ms (fatpack
  core on exact reversals). Neither is a bottleneck.

## 5. Recommendation and risks

Issues: fatpack #5772, openpile #5773, pygef #5774 (label `adopt-oss`).

- **fatpack, ADD.** Register it as an optional, cross-check-only counting path
  and use its mean-stress corrections as a second opinion. Risks: one
  maintainer; bilinear curve cannot represent both tabulated C203 intercepts;
  default load classification differs from this repository's convention.
- **openpile, ADD via subprocess.** Risks: GPL-3.0 (README badge says LGPL;
  PyPI says GPL; treat as GPL until the maintainer clarifies); pins
  `numpy<2`; no tagged GitHub releases. The current
  `geotechnical/crosscheck.py` imports openpile and groundhog in-process; the
  repository rule for GPL code is subprocess only, so the adapter should move
  to a subprocess boundary.
- **pygef, ADD.** Risks: depends on polars; Dutch GEF/BRO formats dominate,
  other CPT formats (AGS4) are not covered.
- **Pipeline checks.** Free span, on-bottom stability, wall thickness and
  collapse remain in-house. Verification against published worked examples
  is the only external evidence available for those modules.

## Sources

- PyPI JSON API for each package (release history, licence metadata), read
  22 Dec 2026.
- GitHub repository pages listed in Table 1, read 22 Dec 2026.
- DNV service pages for FatFree, StableLines and PILSS (commercial tools).
