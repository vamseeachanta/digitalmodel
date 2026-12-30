# Open-source watch list: new releases of every package named in docs/oss-landscape

## Update, 27 December 2026 (first Sunday watch)

### Answer

1. **ADD: move the optional fatpack cross-check from 0.8.3 to 1.3.0** ([#9098](https://github.com/vamseeachanta/digitalmodel/issues/9098)). Five fatpack releases appeared in five days. The new `find_rainflow_ranges(..., residue="half")` counts the residue as ASTM E1049 half cycles, and with the default k = 5000 it reproduces the ASTM E1049 Fig. 6 hand table exactly. On the eight seeded P15 histories, its Miner damage agrees with `digitalmodel.fatigue.rainflow` to a relative difference of at most 5.5e-5. The pin cannot move unchanged: the default `k` rose from 64 to 5000, so `test_fatpack_default_call_uses_other_conventions_on_astm_fig6` fails under 1.3.0. With 1.3.0 the shift on Fig. 6 is 0.0016, and the test asserts that it exceeds 0.05.
2. **PyNiteFEA 3.4.0 and scikit-fem 13.0.0 leave every pilot result unchanged.** The scikit-fem thick-cylinder pilot passes 4 of 4 tests on 12.0.2 and on 13.0.0. The PyNite matched cases, frame pilot and frame chain give 292 passes and the same 2 failures on 3.3.0 and on 3.4.0. Both failures are ill-conditioning refusal tests that pass on the pinned 2.0.2 (294 passed). PyNite 3.x still requires NumPy 2.4 or later, so the 2.0.2 pin stays until the NumPy 2 migration.
3. **Finding on main, independent of the fatpack version:** 8 tests in `tests/fatigue/test_fatpack_matched_cases.py` fail with the locked fatpack 0.8.3. Two causes were found:
   - #5965 is closed. A constant or one-point history now counts nothing, but the tests still expect a zero-range half cycle, and the strict xfail on zero damage now passes.
   - The non-finite message of `TimeSeriesComponents.count_cycles` changed, so the `first at index` match fails.

   This file does not appear to run in the PR gate. No engineering number changes.
4. hypothesis 6.179.0 and basedpyright 1.40.3 are routine releases with no decision needed. The other 75 PyPI packages have no release since their last report.

### 1. Method

Every package named in `docs/oss-landscape/*.md` that publishes to PyPI (80 names) was read from the PyPI JSON API on 27 Dec 2026. The latest version and its upload date were compared with the version recorded in the earlier reports. For each changed package that an earlier pilot exercised, the pilot tests ran on the old and the new version in otherwise identical `uv run --no-project` environments: Python 3.12, NumPy 1.26.4 and the project test extras. As in P15, PyNite 3.x was installed with `--no-deps` beside NumPy 1.26.4. That combination is unsupported upstream.

Packages that are not on PyPI were checked by web search only. The GitHub API of this session reaches only this repository.

### 2. Changed releases

| Package | Recorded | Latest (PyPI upload) | Licence | Earlier report | What changed | Pilot re-run | Verdict |
|---|---|---|---|---|---|---|---|
| fatpack | 0.8.3 (21 Dec 2026) | 1.3.0 (26 Dec 2026); also 0.8.4, 1.0.0, 1.1.0, 1.2.0 | ISC | fatigue-pipe-geotech, fatpack-matched-cases | `residue="half"` (ASTM half cycles, returns counts); default `k` 64 → 5000; `sort_by`, `return_index`; `find_peak_valley_cycles`; Python 3.11 or later | Matched cases: 1 new failure (default-`k` test), 8 failures on main with both versions; FLife 3.0.1 tests pass on both | **ADD** (#9098) |
| PyNiteFEA | 3.3.0 | 3.4.0 (25 Dec 2026) | MIT | fea-structural, pynite-matched-cases-p15 | Minor release; `numpy>=2.4.0` unchanged | Same 292 passes and 2 failures as 3.3.0 | WATCH (pin 2.0.2 until NumPy 2) |
| scikit-fem | 12.0.2 | 13.0.0 (25 Dec 2026) | BSD-3-Clause (LICENSE.md; no PyPI licence field) | fea-structural | Major version: native Gmsh/VTK mesh I/O without meshio, `MappingManifold`, new elements (Morley-Wang-Xu tetrahedra, high-order triangles, Raviart-Thomas, BDM) | 4 of 4 pass on both | WATCH (no change needed) |
| hypothesis | 6.177.3 | 6.179.0 (25 Dec 2026) | MPL-2.0 | dev-tooling | Routine releases | not run | routine |
| basedpyright | 1.40.2 | 1.40.3 (23 Dec 2026) | MIT | dev-tooling | Patch release | not run | routine |

Table 1. Packages with a release since their last scout report. Versions, dates and licence expressions come from the PyPI JSON API, read on 27 Dec 2026.

No release since the last report: moordyn 2.7.2, pyhams 1.3.1, capytaine 3.1.0, moorpy 1.3.0, openraft 2.0.4, wavespectra 4.10.1, mhkit 1.1.2, welib 4.2.1, openseespy 3.8.0.0, anastruct 1.7.1, sectionproperties 3.10.2, gmsh 5.0.0, ngsolve 6.2.2608, meshio 5.3.5, pygmsh 7.1.17, KratosMultiphysics 10.4.4, ccx2paraview 3.2.0, pytest-testmon 2.4.2, pytest-impacted 0.47.3, pytest-xdist 3.9.0, pytest-split 0.11.0, pytest-randomly 5.1.0, ruff 0.17.8, uv 0.14.0, ty 1.5.0, mypy 2.5.0, pyright 1.1.414, tuna 0.5.15, prek 0.6.2, pytest-picked 0.5.1, pytest-durations 1.11.0, pylife 2.3.1, rainflow 3.3.0, pint 0.26.2, py-fatigue 3.1.0, ffpack 0.3.3, fatiguepy 2.3.2, openpile 1.0.3, groundhog 0.15.0, pygef 0.14.2, unyt 3.2.0, FLife 3.0.1, python-ags4 1.2.0, FatigueDS 1.0.1, pystra 2.1.0, geofound 1.1.4, liquepy 0.6.34, d-geolib 2.9.1, pyGCS 1.1.1, SALib 1.6.0, openturns 1.28, chaospy 4.3.21, easyvvuq 1.3, foamlib 1.10.7, PyFoam 2026.6, fluidfoam 0.3.1, pybFoam 0.8.1, pyprecice 3.5.0, smartsim 0.8.0, pymbar 4.0.3, pyblock 0.7.2, pymser 1.0.22, emcee 3.1.6, formulas 1.3.4, pycel 1.0b30, forallpeople 4.0.0, handcalcs 2.4.0, efficalc 1.2.7, docxtpl 0.20.2, docxcompose 2.2.0, typst 0.15.2, xlsxwriter 3.3.7, python-calamine 0.11.0, fastexcel 0.22.0, pypandoc 1.17.

Not on PyPI, checked by web search only (*not verified* against project release pages):

- ESI OpenFOAM v2612: no announcement was found. v2606 remains the latest line named.
- OpenFAST: the documentation lists v5.0.0, dated 12 Mar 2026. Activity had been recorded as "not established" on 22 Dec. OpenFAST is still an external program under #5780.
- CalculiX 2.24, Code_Aster 18.2.1, dolfinx 0.12.0 and OpenFOAM 14: these were not re-checked today.

### 3. Pilot: fatpack 1.3.0 half-residue count against the repository count

Script: `scripts/oss_pilots/fatpack_v1_half_residue.py`. Test: `tests/scripts/test_oss_pilot_fatpack_v1.py`, which skips when fatpack is absent or older than 1.0. Damage uses the repository DNV-RP-C203 D curve in air through `fatigue.damage.miner_damage`. The repository count uses exact turning points. fatpack bins reversals into `k` load classes.

| History | k | Cycles, repository | Cycles, fatpack | Max range, repository / fatpack (MPa) | Class width (MPa) | Damage, fatpack / repository |
|---|---:|---:|---:|---|---:|---:|
| gaussian 1e3, seed 1 | 5000 | 338.5 | 338.5 | 146.0088 / 146.0088 | 0.0292 | 1.000017 |
| gaussian 1e4, seed 2 | 5000 | 3351.0 | 3350.0 | 151.9356 / 151.9356 | 0.0304 | 0.999978 |
| gaussian 1e5, seed 10 | 5000 | 33280.0 | 33269.0 | 172.4756 / 172.4756 | 0.0345 | 1.000023 |
| gaussian 1e5, seed 10 | 65536 | 33280.0 | 33279.0 | 172.4756 / 172.4756 | 0.0026 | 1.000000 |
| uniform 1e4, seed 3 | 5000 | 3357.5 | 3356.5 | 99.9933 / 99.9933 | 0.0200 | 0.999995 |
| integer-valued 1e4 (ties), seed 4 | 5000 | 3225.0 | 3225.0 | 10.0000 / 10.0000 | 0.0020 | 1.000000 |
| integer-valued 1e4 (ties), seed 4 | 65536 | 3225.0 | 3225.0 | 10.0000 / 10.0000 | 0.0002 | 0.999988 |
| sine 0.1 Hz + noise 2e4, seed 7 | 5000 | 6622.0 | 6616.0 | 115.9875 / 115.9875 | 0.0232 | 1.000055 |
| random walk 1e4, seed 5 | 5000 | 2490.0 | 2437.0 | 246.8640 / 246.8640 | 0.0494 | 1.000006 |
| random walk 1e4, seed 5 | 65536 | 2490.0 | 2486.0 | 246.8640 / 246.8640 | 0.0038 | 1.000001 |
| alternating ±1, 1000 points | 5000 | 499.5 | 499.5 | 2.0000 / 2.0000 | 0.0004 | 1.000000 |

Table 2. fatpack 1.3.0 `find_rainflow_ranges(y, k, return_means=True, residue="half")` against `digitalmodel.fatigue.rainflow.rainflow_count`. Run 27 Dec 2026 on Python 3.12. The script prints all 16 rows. The ASTM E1049 Fig. 6 history at k = 5000 gives ranges 3, 4, 6, 8 and 9 with counts 0.5, 1.5, 0.5, 1.0 and 0.5, equal to the hand table.

Findings:

- The cycles that binning loses are smaller than one load class, so their damage share is below 6e-5 for the D curve. Fewer cycles nevertheless mean the public binned call is not a cycle-table comparator. The exact adapter `fatpack_matched_cases.fatpack_exact`, which calls the kernel `find_rainflow_cycles` on exact reversals, stays the comparator for counts.
- On integer-valued histories at k = 65536, the damage ratio (0.999988) is further from 1 than at k = 5000 (1.000000). Values that fall on class boundaries move by up to one class width. A finer `k` therefore does not always improve agreement.
- The comparison checks two implementations of one counting rule. It does not validate the S-N curve or the damage method. Their evidence remains the hand cases cited in `fatpack-matched-cases.md`.

### 4. Recommendation and risks

- Move the pin under #9098 and update the default-`k` test in the same change. Until then, `uv.lock` keeps 0.8.3, and FLife resolves to it. An unlocked `pip install FLife` now pulls fatpack 1.3.0. FLife 3.0.1 passes `k` explicitly, and its pilot tests pass on both versions.
- fatpack 1.x requires Python 3.11 or later, which the repository already requires.
- The 8 failing matched-case tests on main need a separate test fix. They are outside this scout's scope.

### Sources

- PyPI JSON metadata (`https://pypi.org/pypi/<name>/json`) for the 80 packages listed, read on 27 Dec 2026.
- fatpack 1.3.0 sdist README and `rainflow.py` docstrings: https://pypi.org/project/fatpack/1.3.0/
- scikit-fem 13.0.0 changelog: https://pypi.org/project/scikit-fem/13.0.0/
- OpenFAST documentation: https://openfast.readthedocs.io/
- OpenFOAM v2512 announcement: https://www.openfoam.com/news/main-news/openfoam-v2512
