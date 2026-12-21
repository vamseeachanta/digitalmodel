# Open-source geotechnical libraries for offshore wind foundations

Status: survey of 16 December 2026 (GitHub API and PyPI on that date).

Recommendation: use **openpile** to benchmark lateral response (p-y, PISA,
Winkler solver) and **groundhog** to benchmark axial unit resistances and CPT
correlations. Both are GPL-3.0, so digitalmodel (MIT) uses them only at run
time in cross-check tests through `geotechnical/crosscheck.py`; no code is
copied. No maintained open library was found for suction caisson capacity,
pile drivability by wave equation or monopile scour.

| Library | URL | Licence | Last activity | Computes | Tests and CI | Decision |
|---|---|---|---|---|---|---|
| openpile 1.0.3 | github.com/TchilDill/openpile | GPL-3.0 | Commit 2026-05-25, PyPI 2026-05-25 | p-y: API sand and clay, Matlock 1970, modified Matlock, Reese weak rock, Bothkennar clay, PISA Dunkirk sand and Cowden clay, custom PISA; m-t, base shear and moment; API t-z and Q-z; Winkler beam solver | pytest, GitHub Actions | Benchmark against (adapter written) |
| groundhog 0.15.0 | github.com/snakesonabrain/groundhog | GPL-3.0 | main 2025-12-19, DEV 2026-10-30 | API RP 2GEO alpha and beta unit friction and end bearing; Alm and Hamre SRD; CPT processing and correlations; liquefaction; shallow foundations. No p-y, no caisson | 39 test files, GitHub Actions | Benchmark against (adapter written) |
| OpenSeesPy | github.com/zhuminjie/OpenSeesPy | UC Regents licence, non-commercial (not SPDX) | Commit 2026-12-09 | PySimple1, TzSimple1, QzSimple1 springs; nonlinear FE | Large test set | Benchmark only for FE spring response; licence limits commercial use |
| OpenSees xara | github.com/OpenSees/xara | BSD-2-Clause | 2026-12-16 | New Python front end to OpenSees | Not verified | Skip for now; watch |
| GEOLib-Plus (Deltares) | github.com/Deltares/GEOLib-Plus | LGPL-3.0-or-later (PyPI) | Commit 2026-11-16 | CPT file reading (GEF, BRO-XML), Robertson interpretation | 26 test files, CI | Benchmark against for CPT reading |
| GEOLib (Deltares) | github.com/Deltares/GEOLib | MIT | Commit 2026-12-08 | Wrappers for licensed D-Series programs | CI | Skip (engines are commercial) |
| OpenFAST SoilDyn | github.com/OpenFAST/openfast | Apache-2.0 | v5.0.0, 2026-03-12 | Mudline 6x6 stiffness or REDWIN interface for SSI | Regression tests | Adopt by reference when exporting foundation stiffness to OpenFAST |
| op3-framework | github.com/ksk5429/numerical_model | Apache-2.0 | 2026-04-20, 1 star | Modules named for PISA, API RP 2GEO, DNV-RP-E303 | Mostly app tests | Skip: single author, PISA verification pending by its own docs |
| PY_Analysis | github.com/asitha-sena/PY_Analysis | GPL-3.0 | 2024-07-02 | Notebook p-y analysis | None | Skip (openpile covers it) |
| geofound | github.com/eng-tools/geofound | MIT | 2024-03-28 | Shallow bearing capacity | Not verified | Skip |
| CPyT, viktor cpt-interpreter, PileGroupTool, small caisson and wave-equation repos | various | GPL-3.0 or none | 2019 to 2025 | Single methods or apps | None | Skip |

Table 1. Libraries surveyed, with licence, activity and decision.

Notes from use:

- openpile pins numpy below 2.0 (as digitalmodel does). With the test extra's
  coverage 7.3.2 pin, numba must be below 0.60.
- openpile matches supports and layer bottoms to mesh nodes by value; round
  elevations to 1 mm or the solve returns NaN.
- openpile's `API_clay` model is the API RP 2GEO piecewise-linear table; its
  function `utils.py_curves.matlock_1970` is the continuous form.
- groundhog 0.15.0 does not cap alpha at 1.0 in `API_unit_shaft_friction_clay`;
  its PyPI metadata lists no dependencies, so `AxCapCalculation` needs pyproj
  and plotly added by hand.
- Literature for the PISA module: Byrne et al. 2020 and Burd et al. 2020,
  Geotechnique 70(11), with coefficient tables for Dunkirk sand and Cowden clay.
