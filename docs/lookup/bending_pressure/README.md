# Bending with external pressure: lookup tables (P14 module 20)

**Answer.** There are two tables with 538,785 cells in all: 389,025 for the F101 combined-loading check and 149,760 for the API RP 1111 bending-strain check. Neither table has an invariant break. The owner's three invariants hold in every cell of both:

- more moment (or strain) never lowers the utilisation;
- more external pressure never lowers it;
- a thicker wall never raises it.

The F101 table was rebuilt after #6415. Since that change, `dnv_combined_loading_check` evaluates the DNV-OS-F101 (October 2013) Sec. 5 D607 external-overpressure form, the same form as the reference. Its verdict therefore equals the reference verdict in all 389,025 cells and all three safety classes. The four issues the first build found are closed by #6415:

- **#6369, thin-wall breaks.** The first build had 177,784, all at D/t <= 3. The function now refuses D/t below 15, and the table starts there.
- **#6368, form breaks.** The first build had 25,225 cells that the legacy screen passed and the reference failed. `split_disagreements` still recomputes the legacy screen from each cell's inputs. On this grid it would pass 9,326 (low), 11,770 (normal) and 10,772 (high) cells that the D607 form fails.
- **#6370 and #6371, probes.** All nine out-of-range probes are now refused.

The Deckhand tool `pipe_bending_external_pressure` gives the same utilisation, to the last bit, at 34 nodes of the API table. No Deckhand tool calls the F101 function.

## What each table calls

| table | function (no formula repeated) | columns |
|---|---|---|
| `f101_combined` | `subsea.pipeline.pipeline_pressure_dnv.dnv_combined_loading_check` | `util_<class>` (UF of the D607 form, no square root), `pass_<class>` for low, normal, high |
| (same cells, reference) | `code_checks.dnv_os_f101.local_buckling_lcc`, the external-overpressure form (Sec. 5 D607, Eq. 5.28), with f_y = 0.96 SMYS capacities, alpha_c = 1, the same p_c and the safety-class factor for the other limit states. Since #6415 the function delegates to this form, so the columns are a parity check | `ref_util_<class>` (UF), `ref_pass_<class>` |
| `api_bending` | `subsea.pipeline.pipeline_pressure.api_combined_loading_external_check` (the function the Deckhand tool is ported from) | `util_<manufacturing>_<condition>`, `pass_...` for seamless or DSAW, installation or in place (ERW takes the seamless factor) |

Safety class, manufacturing route and load condition are categories, so they are columns of one cell and not axes. Refinement adds midpoints, and a category has none.

## Axes

The report builder requires a positive, finite `smys_mpa` in each recorded
Deckhand cell and the saved live check. Both tables start from the four
recorded strengths of 358, 413, 448 and 482 MPa. New lookups using the default
axes take 360, 415, 450 and 485 MPa from `MATERIAL_LIBRARY` for X52, X60,
X65 and X70 respectively (#1147). These yield strengths agree with
[Nippon Steel's PSL2 properties](https://www.sk.nipponsteel.com/en/products/hot-rolled-steel/steel-for-welded-pipes).

**Recorded F101 grid after refinement**

| axis | range | nodes |
|---|---|---|
| `D_t` | 15 to 100 (the function refuses D/t below 15, #6369) | 19 |
| `p_e_mpa` | external pressure, 0 to 40 MPa | 15 |
| `m_knm` | bending moment, 0 to 2,500 kN m | 15 |
| `s_kn` | effective axial force, -6,000 (compression) to 6,000 kN | 13 |
| `smys_mpa` | 358 to 482 MPa from the recorded cells and refinement midpoints | 7 |

Fixed inputs: D = 0.3239 m, internal pressure 0, f_0 = 0.005, E = 207,000 MPa and nu = 0.3 (the module's defaults).

**Recorded API grid after refinement**

| axis | range | nodes |
|---|---|---|
| `D_t` | 5 to 50 (the function enforces the Eq. (13) upper limit of 50 since #6450) | 24 |
| `p_e_mpa` | 0 to 40 MPa | 15 |
| `strain` | bending strain, 0 to 0.01 | 13 |
| `ovality` | 0 to 0.03, as (Dmax - Dmin)/(Dmax + Dmin) | 8 |
| `smys_mpa` | the same four recorded strengths | 4 |

Both sweeps refined where a pass flag flipped or the utilisation, capped at 2, moved by more than 0.05. Each stopped at its cell cap (400,000 and 150,000): the F101 sweep after one pass, the API sweep after two.

## How to read the tables

- Rebuild them with `python scripts/lookup/build_bending_pressure_tables.py`. This writes `reports/lookup/bending_pressure/{f101_combined,api_bending}.{csv,parquet,meta.json}` and the violation lists (git ignores them), plus `summary.json` here. The measured build time is in `summary.json`. Parquet output requires PyArrow.
- Interpolate with `bending_pressure.lookup_checked(table, outputs, **point)`. The cell functions, grid builders and lookup reject non-finite numbers, booleans, text and negative magnitudes. Axial force is signed. The lookup rejects unknown inputs, including an internal pressure override. Every boolean column is a flag and is never interpolated: the module verdicts `pass_<class>`, the reference verdicts `ref_pass_<class>` and the range flag `in_lcc_d_t_range` (`F101_FLAGS`). Where a flag is the same at every corner with positive interpolation weight its value is in `result.flags`. Where it changes, it is listed in `result.flag_boundary` and `result.trusted` is false. A point outside the grid is clamped and is also not trusted. Asking `lookup_checked` to interpolate a flag, or a column the table lacks, raises an error. Only the module pass flags drive refinement, so the grid is unchanged.
- **Other diameters.** The function depends on D only through t/D, M/D^3 and S/D^2. A cell therefore holds for another diameter D' at the same D/t, pressure and grade, with M scaled by (D'/D)^3 and S by (D'/D)^2. A test checks this at D' = 0.762 m.
- **Interpolation error** at 2,000 random points (absolute, in utilisation, where the direct value is at most 2):

  | table | median | 99th percentile | maximum |
  |---|---|---|---|
  | F101 (`util_normal`) | 0.016 | 0.10 | 0.10 |
  | API (`util_seamless_installation`) | 0.0008 | 0.011 | 0.015 |

  Only 9 of the 2,000 F101 points were trusted and had direct UF at most 2. This sample is too small to establish interpolation accuracy. The broad load ranges often put UF above the cap, especially for thin walls with low capacities. For factored moment, axial-force and pressure ratios `a`, `b` and `q`, respectively, `UF = (a + b²)² + q² = a² + 2ab² + b⁴ + q²`. Doubling moment alone at zero axial force and pressure quadruples UF. The fourth power applies to the axial-force ratio. Flag boundaries excluded 191 F101 points and 435 API points.
- **Screening only.** The tables and the functions they call are screening aids. The F101 function leaves alpha_c (taken as 1), temperature de-rating, the fabrication factor and the t2 thickness basis unqualified; its `standard_compliance` is `NOT_EVALUATED`. A design decision needs an applicable, verified design check, not this table or these functions.
- **Validity.** `in_lcc_d_t_range` marks D/t <= 45. The restricted counts in `summary.json` use `in_criterion_range`, which checks 15 <= D/t <= 45 and |S|/S_p < 0.4. Equality within the repository rounding tolerance is excluded at that strict limit. For table rows the function computes S_p from the fixed diameter, D/t and 0.96 SMYS. It rejects a conflicting `s_p_kn` with a rebuild instruction.

## Invariants (`f101_invariants`, `api_invariants`)

| invariant | F101 breaks | API breaks |
|---|---|---|
| utilisation non-decreasing in moment (F101) or strain (API) | 0 | 0 |
| utilisation non-decreasing in external pressure | 0 | 0 |
| utilisation non-decreasing in D/t (a thicker wall never raises it) | 0 (the first build had 177,784 at D/t <= 3, #6369) | 0 |
| utilisation non-increasing in SMYS | 0 | 0 |
| utilisation non-decreasing in \|axial force\| (F101) or ovality (API) | 0 | 0 |
| safety-class order low <= normal <= high (F101); in place <= installation and seamless <= DSAW (API) | 0 | 0 |
| pass flag = utilisation <= 1 | 0 | 0 |
| module passes only where the reference passes | 0 (the first build had 7,157 low, 10,077 normal and 7,991 high, #6368) | n/a |
| no NaN | 0 | 0 |

The F101 D/t, SMYS, axial-force, moment and pressure checks run on the reference columns too.

**Rebuild saved F101 tables from before #6415** with `python scripts/lookup/build_bending_pressure_tables.py`. Earlier files store capacities on SMYS and square-root utilisations. Current files store capacities on 0.96 SMYS and both utilisation columns hold UF. `split_disagreements` checks both stored capacities and rejects walls below the grid minimum before returning any counts.

Pass the complete saved row to `in_criterion_range`. A row with any of the other lookup axes (`p_e_mpa`, `m_knm` or `smys_mpa`) requires positive finite `smys_mpa`. The standalone form accepts just positive finite `D_t` and `s_p_kn` and signed finite `s_kn`. Use it only with a known capacity on 0.96 SMYS. Dropping the other axes from a saved row prevents verification of that basis.

For example, at D/t 20 and SMYS 482 MPa, the old S_p of 7,545.924 kN gives a ratio of 0.397566 at 3,000 kN. The rebuilt S_p is 7,244.087 kN. The ratio is 0.414131, outside the strict 0.4 limit.

**The legacy screen, kept as a record** (`split_disagreements`). Before #6415 the function returned U = sqrt(a^2 + b^2 + q^2), with M_p and S_p on SMYS, the pressure-containment gamma_SC row and an unfactored pressure term q = p_e/p_c. `split_disagreements` recomputes that screen from each cell's inputs. It counts the cells the screen passes and the D607 form fails, and the differences that alone turn each one to a fail:

| | difference | low | normal | high |
|---|---|---|---|---|
| P | the pressure term has no gamma_m gamma_SC | 4,847 | 7,382 | 8,474 |
| C | M_p and S_p are on SMYS, not f_y = 0.96 SMYS | 2,485 | 2,451 | 1,872 |
| G | the pressure-containment gamma_SC row (1.046, 1.138, 1.308), not the other row (1.04, 1.14, 1.26) | 0 | 131 | 0 |
| F | the form is a^2 + b^2 + q^2, not (a + b^2)^2 + q^2 | 3,122 | 2,996 | 2,716 |
| | only a combination | 1,716 | 1,977 | 517 |
| | cells | 9,326 | 11,770 | 10,772 |

With all four applied, the legacy terms rebuild the stored module and reference
UF to 1.4e-15 relative. The worst cell of the first build used X65 at the
recorded 448 MPa yield strength, D/t 30 and 15 MPa with no moment or force.
The collapse pressure there is 15.0241313 MPa, so the legacy screen gave
q = 0.998394 and passed. The D607 form gives (1.15 × 1.14 × 0.998394)² = 1.713
(normal) and (1.15 × 1.26 × 0.998394)² = 2.093 (high), and fails.

With the current X65 yield strength of 450 MPa, the same geometry gives
p_c = 15.035854 MPa. At 15.03 MPa the unfactored ratio is 0.999611.
For normal safety class, Eq. 5.28 gives UF = (1.15 × 1.14 × p_e / p_c)²
for this empty pipe with no moment or axial force. Both 15 MPa (UF 1.710534)
and 15.03 MPa (UF 1.717383) exceed the limit of 1.

## Hand checks

The diameter is D = 0.3239 m throughout. For F101, f_y = 0.96 SMYS goes into p_c and into the capacities. p_c solves (p - p_el)(p^2 - p_p^2) = p p_el p_p f_0 D/t on (0, min(p_el, p_p)), with p_el = 2E(t/D)^3/(1 - nu^2) and p_p = 2 f_y t/D. The D607 form is UF = (a + b^2)^2 + q^2, with a = g M/M_p, b = g |S|/S_p, q = g p_e/p_c, M_p = f_y (D - t)^2 t, S_p = f_y pi (D - t) t and g = 1.15 gamma_SC (other limit states: 1.04, 1.14, 1.26). The hand values come from a separate bisection, not from the module, and agree with the table nodes to better than 4e-6 (`summary.json`, `hand_cells`). The module and the reference give the same UF. The legacy column is the screen before #6415.

| cell | inputs (D/t, p_e MPa, M kN m, S kN, SMYS MPa, class) | working | UF (hand) | legacy U |
|---|---|---|---|---|
| H1 | 20, 0, 400, 0, 448, normal | t = 0.016195 m; M_p = 430.08e6 x 0.307705^2 x 0.016195 = 659.476 kN m; a = 1.311 x 400/659.476 = 0.795176 | 0.632305 = a^2 | 0.762030 |
| H2 | 20, 20, 0, 0, 448, normal | p_el = 56.8681, p_p = 43.008, p_c = 37.2295 MPa; q = 1.311 x 20/37.2295 = 0.704281 | 0.496011 = q^2 | 0.537209 |
| H3 | 30, 0, 0, 3000, 358, high | t = 0.0107967 m; S_p = 343.68e6 pi x 0.313103 x 0.0107967 = 3,649.90 kN; b = 1.449 x 3000/3649.90463 = 1.190990 | 2.01202 = b^4 | 1.18691 |
| H4 | 15, 30, 700, -1000, 482, low | M_p = 913.132 kN m, S_p = 9,489.33 kN, p_c = 57.7795 MPa; g = 1.196; a = 0.916845, b = 0.126036, q = 0.620982 | 1.25560 | 1.03347 |
| H6 | 20, 20, 400, 0, 448, normal | a = 0.795176, q = 0.704281 | 1.12832 (fails) | 0.932353 (passed) |

H6 is a cell the legacy screen passed and the D607 form fails (#6368). The first build's H5a and H5b (D/t 2.2 and 2.5, the thin-wall break of #6369) are now refused.

The API hand checks use **assumed** RP 1111 factors for D/t up to 50.
The lookup takes f_i = 3.33 for installation and 2.0 in place, and f_o = 0.7
for seamless pipe and 0.6 for DSAW. `test_assumed_api_factors_under_separate_loads`
isolates each term. `test_api_geometry_limits_and_pressure_sign` accepts
D/t = 50 and rejects 50.01.

U = (f_i eps/eps_b + p_e/(f_o p_c))/g, with eps_b = t/(2D), p_c = p_y p_el/sqrt(p_y^2 + p_el^2), p_y = 2 SMYS t/D and g = 1/(1 + 20 delta).

| cell | inputs (D/t, p_e, strain, ovality, SMYS, column) | working | U (hand) |
|---|---|---|---|
| A1 | 20, 10, 0.002, 0.005, 448, seamless installation | eps_b = 0.025; 3.33 x 0.002/0.025 = 0.2664; p_y = 44.8, p_el = 56.8681, p_c = 35.1916; 10/(0.7 x 35.1916) = 0.405941; g = 0.909091 | 0.739575 |
| A2 | 40, 5, 0.001, 0.01, 358, DSAW in place | eps_b = 0.0125; 2.0 x 0.001/0.0125 = 0.16; p_y = 17.9, p_el = 7.10852, p_c = 6.60662; 5/(0.6 x 6.60662) = 1.26136; g = 0.833333 | 1.70563 |

## Deckhand check

`tests/lookup/data/bending_pressure_deckhand_cells.json` holds 34 calls of `pipe_bending_external_pressure`. They were captured from the tool's local stdio server (`mcp-server/local.js`) at the deployed website commit `c6f946f914a3`. 32 are seeded random table nodes and 2 are edge cells. At all 34 nodes the tool's utilisation equals the table's to the last bit, and the PASS or FAIL agrees. One edge cell (zero strain, zero ovality) carries the tool's warning that there is no ovality reduction. The live service was also called once, at A1's inputs. It reported the same commit and returned 0.7395752631386971, which is the table node's value.

## Sources

| value | where it is confirmed | status |
|---|---|---|
| gamma_m = 1.15 | DNV-OS-F101, Jan 2000 amended Oct 2005 (p. 37) and Oct 2013 (Table 5-2, p. 68); public PDFs on rules.dnv.com | confirmed in two editions |
| gamma_SC: pressure containment 1.046, 1.138, 1.308; other 1.04, 1.14, 1.26 | 2005 p. 37 and 2013 Table 5-3, p. 69 | confirmed in two editions |
| alpha_U = 0.96 | 2005 p. 33 and 2013 Table 5-4, p. 70 | confirmed in two editions |
| M_p = f_y (D - t2)^2 t2, S_p = f_y pi (D - t2) t2 | 2005 p. 38 and 2013 Sec. 5 D605, p. 76 | confirmed in two editions |
| f_0 not below 0.005 | 2005 p. 38 and 2013 p. 74 | confirmed in two editions |
| 15 <= D/t2 <= 45 and \|S_Sd\|/S_p < 0.4 for external overpressure | October 2013 Sec. 5 D607, p. 77 | confirmed for this edition |
| E = 207,000 MPa, nu = 0.3 | the module's defaults | **assumed** |
| API RP 1111 factors 3.33 and 2.0, 0.7 and 0.6, g = 1/(1 + 20 delta), eps_b = t/(2D), D/t <= 50 | [API's public summary](https://www.api.org/~/media/files/publications/whats%20new/1111_e5%20pa.pdf) covers the September 2015 fifth edition and does not establish the 2009 factors or limit. | **assumed** |

The original source review covered two editions. The [October 2013 publisher PDF](https://rules.dnv.com/docs/pdf/DNVPM/codes/docs/2013-10/OS-F101.pdf#page=77) confirms the factors on pp. 68–70, capacities on p. 76 and external-overpressure criterion on p. 77. The screen takes alpha_c = 1. Compliance with DNV-ST-F101 (2021) is **not established**.

The collapse calculation uses [EPRG (2022), Sec. 3.1, Eq. (3)](https://www.eprg.net/docs/EPRG_Position_Paper_2022.pdf#page=7). The reference uses the external-pressure branch of `local_buckling_lcc` from DNV-OS-F101 (2013), Sec. 5 D607, Eq. 5.28. The API screen uses constant collapse factors without an erratum adjustment. The module's attribution to RP 1111 (2009) Eq. (10), Sec. 4.3.2.2 Eq. (13) and the May 2011 erratum is **assumed**.

For the original build, an independent calculation solved the dimensionless collapse equation with Brent's method and evaluated both interaction calculations at every node. All 541,440 rows agreed within 1% and all verdicts matched. A separate multilinear interpolation reproduced both seeded error samples.

## Probes (`range_probes`)

`dnv_combined_loading_check` refuses every probe with `ValueError` (#6415). Before that change it accepted all of them:

- NaN M_Sd, S_Sd, p_e or p_li returned a NaN utilisation, and an infinite moment an infinite one (#6370);
- p_e = -5 MPa returned 0.40442, p_li = -5 MPa 0.55485, and M_Sd = True was read as 1 N m (#6370);
- p_li = 20 and p_e = 10 MPa (net internal) returned 0.466550, the same as p_li = 0 (#6371).

These probes call the pipeline function directly. The lookup accepts only external overpressure with zero internal pressure.

## Continual improvement

Record the grade source alongside the strength axis in future comparison
reports so readers can distinguish saved inputs from current defaults.
