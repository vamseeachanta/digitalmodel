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
- `geotechnical/crosscheck.py`: cross-check adapters for openpile 1.0.3 and
  groundhog 0.15.0, run in a separate process through
  `scripts/oss_pilots/geotech_gpl_worker.py` (#5773).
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
  `numpy<2`; no tagged GitHub releases. Since #5773
  `geotechnical/crosscheck.py` runs openpile and groundhog only in a separate
  process (JSON over stdin and stdout); PISA cases are not yet added.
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

## Update, 23 December 2026

Daily scout, fatigue, pipelines, risers and geotechnics. Only candidates and
releases not covered in the 22 December section are listed.

### Answer

1. **ADD FLife 3.0.1 (MIT) as an optional cross-check for spectral fatigue.**
   On two pinned stress PSDs its narrow-band, Wirsching-Light, Dirlik and
   Benasciutti-Tovo damage rates equal those of
   `digitalmodel.fatigue.spectral_fatigue` to a relative difference of at most
   2.9e-15. It also supplies methods this repository does not have
   (Zhao-Baker, alpha-0.75, Jiao-Moan, Lotsberg, bands method, multiaxial PSD
   criteria).
2. **ADD python-ags4 1.2.0 (LGPLv3) as an optional AGS4 reader** for CPT
   and borehole data. It closes the AGS4 gap left by pygef (#5774). No pilot
   was run today.
3. No new open-source code for free span, on-bottom stability, wall thickness
   or collapse was found. The 22 December conclusion stands.

Pilot finding for the in-house module: on the bimodal case (wave band plus a
structural mode near 1 Hz) the Dirlik damage rate is 0.927 times the
time-domain rainflow reference (20 seeds, 1.0 % per-seed spread), so Dirlik
underestimates the reference damage by 7.3 % for that spectrum; Benasciutti-Tovo gives 1.016 and
alpha-0.75 1.004. No existing engineering number changes.

### Candidates

| Name | URL | Licence (SPDX) | Activity (23 Dec 2026) | Validation evidence | Plug-in route | Recommendation |
|---|---|---|---|---|---|---|
| FLife | https://github.com/ladisk/FLife | MIT | 3.0.1, 10 Nov 2026; 2.3, 3.0, 3.0.1 since 22 Oct 2026 | Review paper with open-source support: Zorman, Slavič, Boltežar, Mech. Syst. Signal Process. (2023), doi 10.1016/j.ymssp.2023.110149; pilot below | Optional adapter (`scripts/oss_pilots/flife_pilot.py`) | **ADD** |
| python-ags4 | https://gitlab.com/ags-data-format-wg/ags-python-library | LGPLv3 per PyPI classifier (SPDX LGPL-3.0-only or -or-later not stated; LGPL-3.0 is a deprecated SPDX id) | 1.2.0, 25 Mar 2026; 3 releases since Sep 2024 | Maintained by the AGS data-format working group; ships the AGS4 rule checker | Optional reader for `geotechnical/cpt.py` | **ADD** |
| FatigueDS | https://github.com/ladisk/FatigueDS | MIT | 1.0.1, 16 Nov 2026; 3 releases since 28 Oct 2026 | Documentation examples; no benchmark found | Dependency | WATCH (fatigue damage and extreme response spectra for test specifications; low offshore fit) |
| pystra | https://github.com/pystra/pystra | GPL-3.0-or-later | 2.1.0, 15 Dec 2026; 2.0.0 on 22 Oct 2026 | Textbook FORM/SORM examples in tests | Subprocess only (GPL) | WATCH (second opinion for `subsea/pipeline` reliability) |
| geofound | https://github.com/eng-tools/geofound | MIT | 1.1.4, 28 Mar 2024; no release since | Unit tests | Dependency | WATCH (shallow-foundation bearing capacity cross-check for mudmats; inactive) |
| liquepy | https://pypi.org/project/liquepy/ | MIT | 0.6.34, 12 Jan 2026 | Unit tests | Dependency | SKIP (onshore liquefaction triggering; low fit) |
| d-geolib | https://github.com/Deltares/GEOLib | MIT | 2.9.1, 13 Jul 2026 per PyPI upload | Not assessed | Wrapper only | SKIP (calculations need separately licensed Deltares kernels) |

Table 4. Candidates found on 23 Dec 2026. Licence and release dates come from
the PyPI JSON API. GitHub star counts and commit activity are not established:
the GitHub API was not reachable for repositories outside this one.

Release watch for candidates already listed: fatpack 0.8.3 (21 Dec 2026),
py-fatigue 3.1.0 (1 Dec 2026), pygef 0.14.2 (4 Dec 2026), rainflow 3.3.0
(24 Nov 2026); no change since 22 December. FLife 3.0.1 itself requires
fatpack and rainflow.

### Pilot: FLife 3.0.1

Script: `scripts/oss_pilots/flife_pilot.py`. Test:
`tests/scripts/test_oss_pilot_flife.py` (skips when FLife is absent).
FLife is the optional extra `digitalmodel[flife]` (pinned 3.0.1). The library entry point is
`digitalmodel.fatigue.spectral_flife_crosscheck.crosscheck_spectral_fatigue`: Dirlik from both
libraries and the FLife Jiao-Moan rate with a required split frequency (#5934).

Method. Two one-sided stress PSDs on a 0.0005 Hz grid to 2 Hz:
`narrow` (0.15 to 0.17 Hz, variance 400 MPa²) and `bimodal` (0.08 to 0.14 Hz,
300 MPa², plus 0.90 to 1.10 Hz, 100 MPa²). S-N curve: DNV-RP-C203 (2011)
Table 2-1, class D in air, first segment (m = 3, log10 a = 12.164) as a
single-slope curve. FLife's amplitude intercept is C = a / 2^m. The reference
is a rainflow count (`digitalmodel.fatigue.rainflow_count`) of 20 seeded
random-phase Gaussian histories of 2000 s at 20 Hz each.

| Case | Method | digitalmodel (1/s) | FLife (1/s) | Rel. diff | FLife / time domain |
|---|---|---:|---:|---:|---:|
| narrow | narrow band | 2.64106e-08 | 2.64106e-08 | 1.3e-16 | 1.005 |
| narrow | Wirsching-Light | 2.56330e-08 | 2.56330e-08 | 2.6e-16 | 0.975 |
| narrow | Dirlik | 2.63749e-08 | 2.63749e-08 | 1.3e-16 | 1.003 |
| narrow | Benasciutti-Tovo | 2.63483e-08 | 2.63483e-08 | 2.9e-15 | 1.002 |
| narrow | Zhao-Baker | not implemented | 2.63259e-08 |  | 1.002 |
| narrow | alpha-0.75 | not implemented | 2.63903e-08 |  | 1.004 |
| bimodal | narrow band | 8.41329e-08 | 8.41329e-08 | 0 | 1.808 |
| bimodal | Wirsching-Light | 6.97045e-08 | 6.97045e-08 | 0 | 1.498 |
| bimodal | Dirlik | 4.31433e-08 | 4.31433e-08 | 1.5e-16 | 0.927 |
| bimodal | Benasciutti-Tovo | 4.72636e-08 | 4.72636e-08 | 1.4e-16 | 1.016 |
| bimodal | Zhao-Baker | not implemented | 6.62757e-08 |  | 1.424 |
| bimodal | alpha-0.75 | not implemented | 4.67129e-08 |  | 1.004 |
| bimodal | Jiao-Moan, split at 0.5 Hz | not implemented | 4.88146e-08 |  | 1.049 |
| bimodal | Lotsberg, split at 0.5 Hz | not implemented | 6.51884e-08 |  | 1.401 |
| bimodal | Jiao-Moan, FLife default split | not implemented | 1.20168e-07 |  | 2.582 |
| bimodal | Lotsberg, FLife default split | not implemented | 8.27725e-08 |  | 1.779 |

Table 5. Pilot damage rates. Time-domain means: narrow 2.62857e-08 1/s
(per-seed standard deviation 5.4 %, standard error of the mean 1.2 %);
bimodal 4.65352e-08 1/s (1.0 %, 0.23 %). Each history has about 320 narrow-band
cycles. The two-sided 95 % t interval of the narrow mean (19 degrees of
freedom, t = 2.093) is 2.56185e-08 to 2.69529e-08 1/s (±2.54 %); all six
narrow-case FLife rates lie inside it, Wirsching-Light (2.05 standard errors
below the mean) nearest its lower edge. The bimodal ratios apply to the 20 Hz
sampling rate used here.

Findings.

- Implementation agreement: the four shared closed forms agree to rounding,
  which independently confirms the in-house Dirlik and Benasciutti-Tovo
  (fitted weight, FLife `method 2`) coefficients and the moment convention
  (both use angular-frequency moments of a per-Hz PSD).
- Method choice for bimodal riser and jumper spectra: Dirlik is 7.29 %
  below the time-domain damage here (ratio 0.927111). Benasciutti-Tovo,
  alpha-0.75 and Jiao-Moan (split at 0.5 Hz) do not bracket the reference:
  all three exceed it, by 1.57 %, 0.38 % and 4.90 % (ratios 1.015652,
  1.003819 and 1.048981). This is one spectrum and one
  S-N slope; it is a reason to report a second method, not a general error
  bound.
- Band splitting: FLife's two-band methods default to an equal-variance split,
  which on this spectrum cuts inside the wave band and more than doubles the
  Jiao-Moan estimate. An adapter shall pass the modal gap explicitly.
- Run time: under 15 ms per case for all FLife methods; not a bottleneck.

### Recommendation and risks

Issues: FLife #5934, python-ags4 #5935 (label `adopt-oss`).

- **FLife, ADD.** Register it as an optional cross-check of
  `fatigue/spectral_fatigue.py` and as the source of the two-band methods for
  bimodal riser and jumper spectra. Risks: university group with a small
  maintainer set; three releases in three weeks (API churn; the tuple input
  is already deprecated); FLife amplitude-based S-N convention needs the
  C = a / 2^m conversion at the boundary.
- **python-ags4, ADD.** Optional reader only, beside pygef. Risks: LGPLv3
  (dynamic import as an optional dependency is compatible with this MIT
  repository; do not vendor); depends on pandas; CPT groups (SCPG, SCPT)
  need mapping to the `geotechnical/cpt.py` input columns.

Sources: PyPI JSON API for each package, read 23 Dec 2026; FLife source
docstrings (method references); pilot output from
`scripts/oss_pilots/flife_pilot.py`.

## Update, 30 December 2026

Daily scout, fatigue, pipelines, risers and geotechnics. Only candidates and
releases not covered in the 22 and 23 December sections or the 27 December
watch list are listed.

### Answer

1. **ADD BuckPy 0.1.4 (GPL-3.0-or-later) as an external program for
   probabilistic lateral buckling** ([#9625](https://github.com/vamseeachanta/digitalmodel/issues/9625)).
   It is the first open-source subsea pipeline design code found by these
   scouts. It samples lognormal lateral friction and horizontal
   out-of-straightness per element and reports buckle-formation probability,
   characteristic virtual anchor spacing and characteristic friction at the
   buckles. The repository's `subsea/pipeline/global_buckling/` package is
   deterministic. No pilot was run. Neither the wheel nor the sdist ships an
   example input workbook, and the GUI-first entry point needs a batch wrapper.
2. **WATCH geolysis 0.24.1 (MIT).** Its Vesic factors agree with
   `geotechnical/mudmat.py` to within its own rounding, at most 2.6e-4 at
   phi = 30 deg. It is not usable as a cross-check as released: it fails to
   import with func-validator 1.6.0 (20 Dec 2026), which it does not pin;
   it rounds D/B to one decimal in `d_c`; and there has been no release since
   31 Jan 2026.
3. No new open-source code for free span (DNV-RP-F105), on-bottom stability
   or wall thickness and collapse was found. The 22 December conclusion
   stands for those checks.

### Candidates

| Name | URL | Licence (SPDX) | Activity (30 Dec 2026) | Validation evidence | Plug-in route | Recommendation |
|---|---|---|---|---|---|---|
| BuckPy | https://github.com/Xodus-Group/BuckPy | GPL-3.0-or-later | 0.1.4, 1 Dec 2025; 5 releases, 8 Nov to 1 Dec 2025 | Method papers SPT 2023, ISOPE 2024, SPT 2025; the project site lists benchmarks against two commercial lateral buckling tools (values not read in this run) | External program in its own Python 3.11 environment (exact pins: numpy 1.26.4, numba 0.59.0, scipy 1.12.0, pandas 2.2.1) | **ADD** (#9625) |
| geolysis | https://github.com/patrickboateng/geolysis | MIT | 0.24.1, 31 Jan 2026; no release in last 6 months | Unit tests and coverage CI; factor check below | Optional cross-check of `geotechnical/mudmat.py` | WATCH |
| pyDIGGS | https://github.com/xinp-hub/pydiggs | Apache-2.0 for the code; bundled schemas and data under MPL-2.0, MIT, Energistics PLA, POSC, OGC 2001 and EPSG terms of use, plus Schematron rules with no stated licence | 1.24.2, 20 Dec 2026; 6 releases between 5 and 20 Dec 2026 | Test fixtures from the official DIGGS example files (MPL-2.0); conformance module | Optional reader beside `gef_cpt.py` and `ags4_cpt.py` | WATCH (DIGGS is mainly an onshore exchange format of North American transport agencies; licence of the bundled Schematron rules not established; high release churn) |
| VIVyD | https://gitlab.uliege.be/structural-and-stochastic-dynamics/vivyd | MIT | 1.0.1, 5 Nov 2026; 18 releases since 2 Mar 2026 | Not established (documentation not read in this run) | Dependency | WATCH (VIV wake-oscillator models; requires taichi on Python 3.12, zarr and zenodo-get; no riser fatigue output found) |
| pystrata | https://github.com/arkottke/pystrata | MIT | 0.6.1, 17 Nov 2026 | Not assessed | Dependency | SKIP (1-D seismic site response; low fit) |
| geotech-staff-engineer | https://github.com/soconnell345-geotech/GeotechStaffEngineer | MIT | 5.36.0, 17 Nov 2026 | Not assessed | None | SKIP (requires PyMuPDF, which is AGPL, and pystra, which is GPL, plus an LLM agent stack) |
| geostructpy | https://github.com/albertp16/geostructpy | MIT | 0.3.1, 4 Apr 2026; 3 releases | Not stated | Dependency | SKIP (early; low fit) |
| crackpy | https://pypi.org/project/crackpy/ | MIT | 1.4.0, 8 Oct 2026 | Not assessed | Dependency | SKIP (crack detection from digital image correlation; test-lab tool) |

Table 6. Candidates found on 30 Dec 2026. Licence and release dates come from
the PyPI JSON API. GitHub stars and commit activity are not established: the
GitHub API of this session reaches only this repository.

Release watch for packages already listed in this file: no release since the
27 December watch (fatpack 1.3.0, py-fatigue 3.1.0, openpile 1.0.3, pygef
0.14.2, FLife 3.0.1, python-ags4 1.2.0, pystra 2.1.0, groundhog 0.15.0,
pyLife 2.3.1, rainflow 3.3.0).

### geolysis factor check (not committed as a pilot)

geolysis 0.24.1 with func-validator 1.5.0, Python 3.12. Rectangular base
B = 4 m, L = 8 m, D = 0.5 m; `VesicBearingCapacityFactors`,
`VesicShapeFactors` and `VesicDepthFactors` were called directly and compared
with `mudmat.bearing_capacity_factors`, `_shape_factors` and `_depth_factors`.

| phi (deg) | Factor | digitalmodel | geolysis | Rel. diff | Cause |
|---:|---|---:|---:|---:|---|
| 30 | Nc | 30.139628 | 30.14 | +1.2e-05 | rounding to 2 decimals |
| 30 | Nq | 18.401122 | 18.40 | -6.1e-05 | rounding |
| 30 | Ngamma | 15.069814 (Brinch Hansen, 1.5 (Nq - 1) tan phi) | 22.40 (Vesic, 2 (Nq + 1) tan phi) | +0.486 | different method |
| 30 | sc, sq, sgamma | 1.305265, 1.288675, 0.800000 | 1.305, 1.289, 0.800 | at most 2.5e-04 | rounding to 3 decimals |
| 30 | dc, dq | 1.038158, 1.036084 | 1.038, 1.036 | at most 1.5e-04 | rounding |
| 0 | Nc | 5.141593 | 5.14 | -3.1e-04 | fixed constant 5.14 |
| 0 | sc | 1.100 (1 + 0.2 B'/L') | 1.097 (1 + (B/L) Nq/Nc) | -2.7e-03 | different method |
| 0 | dc | 1.050 (1 + 0.4 D/B, D/B = 0.125) | 1.040 | -9.5e-03 | geolysis rounds D/B to 0.1 before use |

Table 7. Factor comparison. The ultimate capacities were not compared: the
geolysis inclination factors use the load angle (Meyerhof), while the
repository uses the Brinch Hansen H/V forms, and geolysis rounds the
capacity to 0.1 kPa.

Findings:

- The shared closed forms (Nc, Nq, the De Beer and Vesic shape factors and
  the Brinch Hansen depth factors) agree with the repository to rounding.
  This is a second implementation of the same formulas, not validation.
- The Ngamma spread between methods is 49 % at phi = 30 deg. A drained
  mudmat result should state which Ngamma it uses. The repository's
  docstring already states Brinch Hansen.
- The D/B rounding in geolysis `d_c` is a defect for shallow mudmat
  embedment. With D/B = 0.125, dc is 0.95 % low.

### Recommendation and risks

- **BuckPy, ADD as an external program (#9625).** Risks: GPL-3.0-or-later
  means a separate process only, never an import into `src/`. It pins exact
  2024 numerical versions, so it needs its own environment. There has been
  no release since 1 Dec 2025. The Excel input format is undocumented, and
  the entry point opens a GUI.
- **geolysis, WATCH.** Revisit when a release pins func-validator and stops
  rounding D/B. It would then give a Vesic Ngamma and Terzaghi spread for
  `mudmat.py` at little cost.
- **pyDIGGS, WATCH.** Revisit if a DIGGS CPT file arrives from a project. The
  bundled Energistics and Schematron terms should be reviewed before
  pyDIGGS becomes an optional extra.

Sources: PyPI JSON API for each package, read 30 Dec 2026; BuckPy 0.1.4
sdist (module and function names) and project site https://buckpy-org.github.io/;
pyDIGGS 1.24.2 wheel `NOTICE` and licence files; geolysis 0.24.1 wheel
(`bearing_capacity/ubc/_vesic_ubc.py`).
