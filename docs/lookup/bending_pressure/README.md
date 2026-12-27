# Bending with external pressure: lookup tables (P14 module 20)

**Answer.** There are two tables with 541,440 cells in all. The legacy F101 combined-loading screen has 391,680 cells and the API RP 1111 bending-strain table has 149,760. The F101 table has 203,009 invariant breaks with two causes:

- **177,784 thin-wall breaks (#6369).** Below D/t 3, a thicker wall can raise the utilisation, because M_p = SMYS (D - t)^2 t falls once t > D/3. The function accepts any wall below D/2.
- **25,225 form breaks (#6368).** Counted over the three safety classes, these are cells the module passes and the external-overpressure reference calculation fails. Its worst case passes a pipe at 99.8 % of its collapse pressure (D/t 30, p_e 15 MPa, X65, no moment or force), where the reference gives 1.447 in the high class.

The API table has no break. The out-of-range probes found #6370 (NaN, infinite, negative and boolean loads accepted) and #6371 (net internal pressure judged against the collapse pressure). The Deckhand tool `pipe_bending_external_pressure` gives the same utilisation, to the last bit, at 34 nodes of the API table. No Deckhand tool calls the F101 function.

The owner's three invariants hold everywhere outside D/t < 3, in both tables:

- more moment (or strain) never lowers the utilisation;
- more external pressure never lowers it;
- a thicker wall never raises it.

## What each table calls

| table | function (no formula repeated) | columns |
|---|---|---|
| `f101_combined` | `subsea.pipeline.pipeline_pressure_dnv.dnv_combined_loading_check` | `util_<class>`, `pass_<class>` for low, normal, high |
| (same cells, reference) | `code_checks.dnv_os_f101.local_buckling_lcc`, the external-overpressure form, with f_y = 0.96 SMYS capacities, alpha_c = 1, the same p_c and the safety-class factor for the other limit states | `ref_util_<class>`, `ref_pass_<class>` |
| `api_bending` | `subsea.pipeline.pipeline_pressure.api_combined_loading_external_check` (the function the Deckhand tool is ported from) | `util_<manufacturing>_<condition>`, `pass_...` for seamless or DSAW, installation or in place (ERW takes the seamless factor) |

Safety class, manufacturing route and load condition are categories, so they are columns of one cell and not axes. Refinement adds midpoints, and a category has none.

## Axes

**F101** (`F101_AXES`; the final node counts follow refinement):

| axis | range | nodes |
|---|---|---|
| `D_t` | 2.2 to 100 (the function accepts any wall below D/2) | 32 |
| `p_e_mpa` | external pressure, 0 to 40 MPa | 15 |
| `m_knm` | bending moment, 0 to 2,500 kN m | 17 |
| `s_kn` | effective axial force, -6,000 (compression) to 6,000 kN | 12 |
| `smys_mpa` | 358, 413, 448, 482: X52, X60, X65, X70, the four grades of `MATERIAL_LIBRARY` | 4 |

Fixed inputs: D = 0.3239 m, internal pressure 0, f_0 = 0.005, E = 207,000 MPa and nu = 0.3 (the module's defaults).

**API** (`API_AXES`):

| axis | range | nodes |
|---|---|---|
| `D_t` | 5 to 50 (the function enforces the Eq. (13) upper limit of 50 since #6450) | 24 |
| `p_e_mpa` | 0 to 40 MPa | 15 |
| `strain` | bending strain, 0 to 0.01 | 13 |
| `ovality` | 0 to 0.03, as (Dmax - Dmin)/(Dmax + Dmin) | 8 |
| `smys_mpa` | the same four grades | 4 |

Both sweeps refined where a pass flag flipped or the utilisation, capped at 2, moved by more than 0.05. Each stopped at its cell cap (400,000 and 150,000) after two passes.

## How to read the tables

- Rebuild them with `python scripts/lookup/build_bending_pressure_tables.py`. This writes `reports/lookup/bending_pressure/{f101_combined,api_bending}.{csv,parquet,meta.json}` and the violation lists (git ignores them), plus `summary.json` here. The measured build time is in `summary.json`. Parquet output requires PyArrow.
- Interpolate with `bending_pressure.lookup_checked(table, outputs, **point)`. The cell functions, grid builders and lookup reject non-finite numbers, booleans, text and negative magnitudes. Axial force is signed. The lookup rejects unknown inputs, including an internal pressure override. Every boolean column is a flag and is never interpolated: the module verdicts `pass_<class>`, the reference verdicts `ref_pass_<class>` and the range flag `in_lcc_d_t_range` (`F101_FLAGS`). Where a flag is the same at every corner with positive interpolation weight its value is in `result.flags`. Where it changes, it is listed in `result.flag_boundary` and `result.trusted` is false. A point outside the grid is clamped and is also not trusted. Asking `lookup_checked` to interpolate a flag, or a column the table lacks, raises an error. Only the module pass flags drive refinement, so the grid is unchanged.
- **Other diameters.** The function depends on D only through t/D, M/D^3 and S/D^2. A cell therefore holds for another diameter D' at the same D/t, pressure and grade, with M scaled by (D'/D)^3 and S by (D'/D)^2. A test checks this at D' = 0.762 m.
- **Interpolation error** at 2,000 random points (absolute, in utilisation, where the direct value is at most 2):

  | table | median | 99th percentile | maximum |
  |---|---|---|---|
  | F101 (`util_normal`) | 0.0044 | 0.023 | 0.042 |
  | API (`util_seamless_installation`) | 0.0008 | 0.011 | 0.015 |

  Most random F101 points fail by a wide margin, so only 169 of them were compared. 285 F101 points and 435 API points sit on a flag boundary and are not trusted.
- **Screening only.** The tables and the functions they call are screening aids. A direct call removes the interpolation error but not the form disagreement: at H6 below, the module passes at 0.932353 where the reference fails at 1.06222. A design decision needs an applicable, verified design check, not this table or these functions.
- **Validity.** `in_lcc_d_t_range` marks D/t <= 45, the upper limit of the DNV load-controlled criterion. This flag alone does not establish applicability. The restricted counts below also require D/t >= 15 and |S|/S_p < 0.4. Equality within the repository rounding tolerance is excluded at that strict limit.

## Invariants (`f101_invariants`, `api_invariants`)

| invariant | F101 breaks | API breaks |
|---|---|---|
| utilisation non-decreasing in moment (F101) or strain (API) | 0 | 0 |
| utilisation non-decreasing in external pressure | 0 | 0 |
| utilisation non-decreasing in D/t (a thicker wall never raises it) | 177,784, all at D/t <= 3 (#6369) | 0 |
| utilisation non-increasing in SMYS | 0 | 0 |
| utilisation non-decreasing in \|axial force\| (F101) or ovality (API) | 0 | 0 |
| safety-class order low <= normal <= high (F101); in place <= installation and seamless <= DSAW (API) | 0 | 0 |
| pass flag = utilisation <= 1 | 0 | 0 |
| module passes only where the reference passes | 7,157 low, 10,077 normal, 7,991 high (#6368) | n/a |
| no NaN | 0 | 0 |

The F101 D/t, SMYS, axial-force, moment and pressure checks run on the reference columns too. The thin-wall breaks appear in both, because `code_checks.dnv_os_f101.plastic_moment_capacity` uses the same thin-wall M_p.

**Why the module passes where the reference fails** (`split_disagreements`). The four differences between the two are listed below. The count after each is the disagreeing cells that the difference alone turns to a fail, for the normal class (2,437 cells need a combination):

| | difference | cells |
|---|---|---|
| P | the pressure term has no gamma_m gamma_SC | 4,275 |
| C | M_p and S_p are on SMYS, not f_y = 0.96 SMYS | 3,278 |
| G | the pressure-containment gamma_SC row (1.138) is used, not the row for the other limit states (1.14) | 176 |
| F | the form is a^2 + b^2 + q^2, not (a + b^2)^2 + q^2 | 3,025 |

With all four applied, the module's terms rebuild the reference to 1.3e-15. Inside 15 <= D/t <= 45 and |S|/S_p < 0.4 (S_p on f_y = 0.96 SMYS), 2,085, 3,058 and 3,518 cells (low, normal, high) disagree.

The largest reference utilisation where the module passes (`summary.json`):

| class | whole table | cell | inside the range above | cell |
|---|---|---|---|---|
| low | 1.309875 | D/t 12.2474, 2.5 MPa, 400 kN m, -6,000 kN, X52 | 1.194079 | D/t 30, 15 MPa, no load, X65 |
| normal | 1.331753 | D/t 32.4037, 1.25 MPa, 150 kN m, -3,000 kN, X65 | 1.308894 | D/t 30, 15 MPa, no load, X65 |
| high | 1.446673 | D/t 30, 15 MPa, no load, X65 | 1.446673 | the same cell |

The overall maximum is 1.446673, in the high class. At D/t 30, 15 MPa and X65 the collapse pressure is 15.0241313 MPa, so the module gives q = 15/15.0241313 = 0.998394 and passes every class. The reference multiplies q by gamma_m gamma_SC: 1.15 x 1.04 = 1.196 gives 1.194079 (low), 1.15 x 1.14 = 1.311 gives 1.308894 (normal) and 1.15 x 1.26 = 1.449 gives 1.446673 (high).

## Hand checks

The diameter is D = 0.3239 m throughout. For F101, f_y = 0.96 SMYS goes into p_c. p_c solves (p - p_el)(p^2 - p_p^2) = p p_el p_p f_0 D/t on (0, min(p_el, p_p)), with p_el = 2E(t/D)^3/(1 - nu^2) and p_p = 2 f_y t/D. The module's utilisation is U = sqrt(a^2 + b^2 + q^2), with a = g M/M_p, b = g |S|/S_p, q = p_e/p_c and g = 1.15 gamma_SC (containment row). The hand values come from a separate bisection, not from the module, and agree with the table nodes to better than 3e-6 (`summary.json`, `hand_cells`).

| cell | inputs (D/t, p_e MPa, M kN m, S kN, SMYS MPa, class) | working | U (hand) | U (reference) |
|---|---|---|---|---|
| H1 | 20, 0, 400, 0, 448, normal | t = 0.016195 m; M_p = 448e6 x 0.307705^2 x 0.016195 = 686.955 kN m; a = 1.3087 x 400/686.955 | 0.762030 | 0.795176 = 1.311 x 400/(0.96 x 686.955) |
| H2 | 20, 20, 0, 0, 448, normal | p_el = 56.8681, p_p = 43.008, p_c = 37.2295 MPa; q = 20/37.2295 | 0.537209 | 0.704281 = 1.311 x q |
| H3 | 30, 0, 0, 3000, 358, high | t = 0.0107967 m; S_p = 358e6 pi x 0.313103 x 0.0107967 = 3,801.98 kN; b = 1.5042 x 3000/3801.98 | 1.18691 | 1.41846 = (1.449 x 3000/(0.96 x 3801.98))^2 |
| H4 | 15, 30, 700, -1000, 482, low | M_p = 951.179 kN m, S_p = 9,884.72 kN, p_c = 57.7795 MPa; a = 0.885249, b = 0.121693, q = 0.519215 | 1.03347 | 1.12054 |
| H5a | 2.2, 0, 50, -1000, 358, low | t = 0.147227 m; M_p = 1,645.17 kN m; a = 0.0365586, b = 0.0411186 | 0.0550207 | 0.0396770 |
| H5b | 2.5, 0, 50, -1000, 358, low | t = 0.129560 m (thinner); M_p = 1,751.78 kN m (larger); a = 0.0343337, b = 0.0424779 | 0.0546185 | 0.0374946 |
| H6 | 20, 20, 400, 0, 448, normal | a = 0.762030, q = 0.537209 | 0.932353 (passes) | 1.06222 (fails) |

H5a and H5b show the thin-wall break: the thicker wall has the higher utilisation. H6 is a cell the module passes and the reference fails.

For API, U = (f_i eps/eps_b + p_e/(f_o p_c))/g, with eps_b = t/(2D), p_c = p_y p_el/sqrt(p_y^2 + p_el^2), p_y = 2 SMYS t/D and g = 1/(1 + 20 delta):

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
| load-controlled criterion for D/t <= 45 | 2005 (D/t <= 45) and 2013 (15 <= D/t2 <= 45) | upper limit confirmed; lower limit 15 and \|S_Sd\|/S_p < 0.4 are in 2013 only: **assumed** |
| E = 207,000 MPa, nu = 0.3 | the module's defaults | **assumed** |
| API RP 1111 factors 3.33 and 2.0, 0.7 and 0.6, g = 1/(1 + 20 delta), eps_b = t/(2D), D/t <= 50 | the module and tool docstrings (2009 edition, May 2011 errata); the standard is not free, and no second public source was found | **assumed** |

The confirmation column records the original source review. Independent verification against the publisher PDFs is **not established** because they were inaccessible during the second read. The module uses a legacy interaction screen. Compliance with DNV-ST-F101 (2021) is **not established**.

The collapse calculation follows the equation attributed to EPRG (2022), Sec. 3.1, Eq. (3) in `pipeline_pressure_dnv`. The reference uses the external-pressure branch attributed to DNV-OS-F101 (2013), Sec. 5 D605, Eq. (5.28) in `local_buckling_lcc`. Its equation number is unverified. The API screen uses the module's 2009 Eq. (10) and Sec. 4.3.2.2 Eq. (13) implementation with the printed collapse factors. It omits the May 2011 erratum adjustment.

An independent calculation solved the dimensionless collapse equation with Brent's method and evaluated both interaction calculations at every node. All 541,440 rows agreed within 1% and all verdicts matched. A separate multilinear interpolation reproduced both seeded error samples.

## Probes (`range_probes`)

`dnv_combined_loading_check` accepts every probe:

- NaN M_Sd, S_Sd, p_e or p_li returns a NaN utilisation, and an infinite moment an infinite one (both with pass False);
- p_e = -5 MPa returns 0.40442 and p_li = -5 MPa returns 0.55485;
- M_Sd = True is read as 1 N m (0.26925).

All of these are #6370. With p_li = 20 and p_e = 10 MPa (net internal), it returns 0.466550, the same as with p_li = 0 (#6371). These probes call the pipeline function directly. The lookup accepts only external overpressure with zero internal pressure.
