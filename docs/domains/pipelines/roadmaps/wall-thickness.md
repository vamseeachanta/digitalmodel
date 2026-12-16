# Pipeline wall thickness across codes

## Notepad

**Design question.** For one pipe, which code and which limit state set the
wall? Track pressure containment (burst or hoop stress), external collapse,
propagating buckle and combined loading side by side, with the edition each
module cites.

**Starting point.** Nine design codes are registered in one
[strategy engine](../../../../src/digitalmodel/structural/analysis/wall_thickness.py)
under [wall_thickness_codes/](../../../../src/digitalmodel/structural/analysis/wall_thickness_codes/).
[compare_codes](../../../../src/digitalmodel/structural/analysis/wall_thickness_comparison.py)
runs one pipe through several codes and reports utilisation. Sizing (solving
for the wall) exists only in the
[subsea pressure workflow](../../../../src/digitalmodel/subsea/pipeline/pipeline_pressure_workflow.py),
and only for DNV pressure containment and API RP 1111 collapse.

**Gap.** Utilisation is available for every registered code; required wall
thickness is not. Four separate implementations overlap and disagree on some
factors (see Gaps). The ASME B31.4 and B31.8 collapse and propagation checks
reuse the API RP 1111 equations and factors, so they add no independent ASME
result.

**Worked comparison.** The public article "Pipeline wall thickness across
codes" sizes one X65 pipe (outside diameter 323.850 mm) under API RP 1111,
DNV-ST-F101, ASME B31.4 and ASME B31.8 with the strategy engine. Propagating
buckle governs in every code (22.401 mm to 23.009 mm); pressure containment
governs a wall protected by buckle arrestors (14.622 mm to 15.417 mm).

## Implementations

| Implementation | Path | Codes and scope | Tests |
| --- | --- | --- | --- |
| Strategy engine (utilisation by code) | `src/digitalmodel/structural/analysis/wall_thickness.py`, `wall_thickness_codes/*.py` | Nine codes, listed in the next table. Analyzer, `compare_codes`, phases, parametric sweep, moment-tension lookup and reports. | `tests/structural/analysis/` (7 files, 219 tests including the F101 combined-form review), `tests/test_wall_thickness_codes/` (7 files, 144 tests), `tests/test_wall_thickness*.py` (15 files, 294 tests) |
| Subsea pressure functions and sizing | `src/digitalmodel/subsea/pipeline/pipeline_pressure.py`, `pipeline_pressure_dnv.py`, `pipeline_pressure_workflow.py` | API RP 1111 burst, internal pressure check, collapse with ovality and manufacturing factor, propagating buckle, combined loading (internal and external). DNV-ST-F101 burst, pressure containment, collapse, propagating buckle, combined loading. Sizing: `dnv_wall_thickness`, `_min_wt_for_api_collapse`, `WallThicknessSizingWorkflow`. | `tests/subsea/pipeline/test_pipeline_pressure.py` (116), `test_api_rp_1111.py` (19), `test_dnv_collapse_basis.py` (9), `test_dnv_collapse_root.py` (25) |
| DNV-OS-F101 code check | `src/digitalmodel/code_checks/dnv_os_f101.py` | DNV-OS-F101 (2013): pressure containment resistance, load-controlled local buckling, collapse (cubic roots), propagation pressure and check. | `tests/code_checks/test_dnv_os_f101.py` (76) |
| API RP 1111 installation | `src/digitalmodel/subsea/pipeline/api_rp_1111_installation.py` | S-lay sagbend and overbend bending strain. | `tests/subsea/pipeline/test_api_rp_1111_installation.py` (7) |
| Legacy pipe capacity | `src/digitalmodel/structural/pipe_capacity/` | Config-driven ASME B31, API STD 2RD, API RP 1111, DNV-OS-F101 and others through `pipe_components.py`. | `tests/infrastructure/unit/test_pipe_capacity_codes.py` (7), `test_pipe_capacity_dnv.py` (5); trend checks only |
| Website calculator | `aceengineer-website/assets/js/wall-thickness-engine.js` | Separate JavaScript copy: Barlow burst, elastic collapse only, minimum wall for burst. Not driven by digitalmodel. | `aceengineer-website/tests/js/wall-thickness.test.js` |

Table 1. Wall thickness implementations, December 2026. Test counts are
collected tests on `main` at 1680521f5; all 922 tests in the listed files pass.

## Limit states by code (strategy engine)

| Code (edition cited in `codes.py`) | Pressure containment or hoop stress | External collapse | Propagating buckle | Combined loading |
| --- | --- | --- | --- | --- |
| API RP 1111 (2015; 1999 selectable) | Burst, thin and thick wall at D/t = 15, f_d = 0.72 on net pressure | Elastic-yield transition, f_c = 0.80, no ovality term | 24 SMYS (t/D)^2.4, f_p = 0.80 (0.72 for 1999) | Not in the strategy; in the subsea module |
| DNV-ST-F101 (2021; DNV-OS-F101 2007 selectable) | p_b(t1) with f_cb and 2/sqrt(3); gamma_SC, gamma_m | Eq. 5.9 cubic, f_0 = 0.005, alpha_fab | 35 f_y alpha_fab (t2/D)^2.5 | Root-sum-square form; review record status `failed` (equivalence not established) |
| ASME B31.4 (2019) | Barlow, F = 0.72, E = 1.0, T = 1.0, gross internal pressure, corrosion deducted | Same equation and factor as API RP 1111 | Same equation and factor as API RP 1111 | None |
| ASME B31.8 (2020) | Barlow, F = 0.72, E = 1.0, T = 1.0, net pressure, nominal wall | Same equation and factor as API RP 1111 | Same equation and factor as API RP 1111 | None |
| ISO 13623 (2017) | 2 t f_y e_j / (D gamma_s), gamma_s = 1.39, corroded wall | Cubic, f_0 = 0.005, f_c = 0.80 | 24 sigma_y (t/D)^2.4, f_p = 0.80 | None |
| PD 8010-2 (2015) | Hoop stress, f_d = 0.72, corroded wall | Cubic, f_0 = 0.005, f_c = 0.80 | 24 sigma_y (t/D)^2.4, f_p = 0.80 | None |
| DNV-ST-F201 (2021) | Burst LRFD with gamma_dyn | Inside the combined check | None | Eqs. 5.25 to 5.26 moment-tension-pressure |
| API RP 2RD (2013) | Burst, f_d = 0.667; hoop stress 0.6 SMYS | f_c = 0.667 | None | None |
| API STD 2RD (2013) | Burst, F_d = 0.80 | F_d = 0.60 | None | F_d = 0.80 |

Table 2. Limit states each registered strategy evaluates. Factors are the
values in the module source; each module's docstring names the clause it
follows. Edition support was checked only against the code, not against the
standards' text.

## Gaps

1. **No sizing in the strategy engine.** Every strategy returns utilisation for
   a given wall. Required wall thickness by code and limit state needs an
   external solve; the article uses bisection on `perform_analysis`.
2. **DNV edition factors are not applied.** `DnvStF101Strategy` reads
   gamma_SC from `DesignFactors` (2021 values), not from its own
   `EDITION_FACTORS`. Selecting `edition=2007` relabels the result
   DNV-OS-F101 (2007) but returns the same utilisation; for a 323.850 mm,
   12.700 mm X65 pipe at 33 MPa both editions give 1.223 with gamma_SC = 1.138.
3. **Two DNV pressure containment formulations disagree.** The strategy uses
   2 t1/(D - t1) (2/sqrt(3)) f_cb and treats the input as local incidental
   pressure. `dnv_wall_thickness` uses 2 t/D SMYS alpha_U with gamma_inc = 1.1.
   For the worked pipe at 30 MPa design pressure, the strategy needs
   15.417 mm and `dnv_wall_thickness` returns 18.576 mm.
4. **Two API RP 1111 factor sets.** The strategy uses f_c = 0.80 for collapse
   and f_p = 0.80 for propagating buckle. The subsea module uses f_o = 0.7
   (seamless, ERW) or 0.6 (DSAW) with an ovality factor, and p_p / 1.3. For
   the worked pipe at 1,500 m: collapse 11.963 mm against 12.679 mm;
   propagation 23.009 mm against 23.389 mm.
5. **ASME collapse and propagation are not code-specific.** The B31.4 and B31.8
   strategies copy the API RP 1111 equations and factors. The clause numbers in
   `manifest.yaml` (S403.2.2, S403.2.3) are not verified against the ASME text.
6. **B31.4 and B31.8 differ on inputs, not on equations.** B31.4 uses gross
   internal pressure and deducts corrosion; B31.8 uses net pressure on the
   nominal wall. Neither applies a fabrication tolerance or an ovality term.
7. **DNV combined loading is a simplified form.** The root-sum-square
   interaction failed its equivalence review
   (`docs/domains/structural/reviews/f101-combined-form-review.md`). The
   load-controlled check in `code_checks/dnv_os_f101.py` and the subsea
   `dnv_combined_loading_check` are separate implementations.
8. **Edition labels differ across modules.** `api_rp_1111_installation.py`
   cites the 4th Edition as 2009; `codes.py` cites API RP 1111 as 2015.
9. **The website calculator is a separate copy.** It checks Barlow burst and
   elastic collapse only, so its collapse result is not the elastic-plastic
   value any strategy returns.
10. **Corroded pipe capacity is a different standard.**
    `docs/domains/dnv-f101-hardening-2026-06-28.md` covers DNV-RP-F101
    (corroded pipelines) in `asset_integrity/dnv_rp_f101.py`, not
    DNV-ST-F101 wall sizing.

## Next steps, in order

1. Add `required_wall_thickness(code, limit_state, geometry, material, loads)`
   to the strategy engine. Check it against `dnv_wall_thickness` and
   `_min_wt_for_api_collapse` with matched factors, and against the article's
   bisection values.
2. Apply edition factors in `DnvStF101Strategy` (gamma_SC from
   `EDITION_FACTORS`) and add a test that 2007 and 2021 give different
   utilisation.
3. Reconcile the DNV pressure containment formulations: one equation, one
   treatment of gamma_inc, with the subsea functions calling the strategy.
4. Reconcile the API RP 1111 collapse and propagation factors between the
   strategy and the subsea module; add ovality and manufacturing factor to the
   strategy.
5. Verify the ASME B31.4 and B31.8 collapse and propagation clauses against
   the cited editions; replace or remove the copied API checks.
6. Replace the DNV root-sum-square combined form with the code's load-controlled
   criterion, reusing `code_checks/dnv_os_f101.local_buckling_lcc`.
7. Drive the website calculator from the strategy engine (or from a published
   golden table) so the site and the library return the same wall.
8. Retire `structural/pipe_capacity/` once the strategy engine covers its
   codes; its tests check trends only.

[Riser road maps](../../risers/roadmaps/README.md) cover dynamic risers under
DNV-ST-F201 and API STD 2RD.
