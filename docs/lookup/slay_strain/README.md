# S-lay overbend and sagbend strain as a lookup table (P14 module 25)

**Answer.** The table has 298,908 cells. Of 43 invariants, 41 hold in every cell. These include:

* overbend strain = D / (2 R) exactly, both in `lay_geometry` and in `slay_bending_check`;
* a smaller stinger radius never lowers the overbend strain or any overbend or API utilisation.

Two invariants break. Both have the same cause, #6423: `SLayConfig` (the OrcaFlex pre-processor) rounds the strains it returns to 6 decimals.

* 249,527 cells break "SLayConfig overbend strain = D / (2 R)".
* All 298,908 cells break "SLayConfig sagbend strain = lay_geometry sagbend strain".
* Every difference is at most 5e-7, which is half the rounding unit.
* The largest overbend error is 1.18 %, and 11,592 strains come back as 0.

Four issues were filed:

* #6423: the rounding.
* #6424: booleans are read as 1 by `lay_geometry`, `sagbend_check`, `PipeSection`, `bending_strain_from_radius`, `PipelayPipeProperties` and `SLayConfig`.
* #6425: `sagbend_check` accepts `dynamic_factor` = 0, which drops the bending strain.
* #6426: `SLayConfig` accepts infinite radius, tension and depth, and returns a zero strain.

Issues #6424 to #6426 came from unusual-input probes. None of them reaches a table cell.

The Deckhand tool `slay_strain` matches the table at all 15 nodes checked. Its strains and utilisations equal the table's to the last bit, and its PASS/FAIL agrees at all 15 nodes. Six hand calculations agree with the table to within 4e-6 (relative).

## How to read the table

* **Inputs.** There are four:
  * `R`: the stinger (overbend) radius, in m.
  * `depth`: the water depth, in m. The stinger tip is at the surface, so the suspended height equals the depth.
  * `OD`: the steel outside diameter, in m.
  * `H_kN`: the horizontal lay tension at touchdown, in kN.

  Call `digitalmodel.lookup.slay_strain.lookup_slay(table, R=..., depth=..., OD=..., H_kN=...)`, or read the CSV row at a node.
* **Grade.** The grade is not an axis. Each cell has one column per grade for X52, X60, X65 and X70, for example `ob_util_X65`.
* **Geometry columns.** These come from the natural catenary of `installation.pipelay.screening.lay_geometry`:
  * `w_N_per_m`: the submerged weight of bare steel pipe, from `PipelayPipeProperties`.
  * `sagbend_radius_m`: a = H / w.
  * `top_tension_kN`: H + w × depth.
  * `departure_angle_deg` and `suspended_length_m`.
  * `sagbend_strain`: D / (2 a).
  * `overbend_strain`: D / (2 R).
* **Criterion columns (`installation.pipelay.ils.criteria`, static analysis).** These are the checks of the lay report:
  * `ob_strain_<g>` and `ob_util_<g>`: the overbend strain (bending plus top tension / EA) and its ratio to the grade limit. The limits are 0.205, 0.230, 0.250 and 0.270 % for X52, X60, X65 and X70.
  * `sb_stress_MPa_<g>` and `sb_util_<g>`: the sagbend von Mises stress of an empty pipe, and its ratio to 87 % of SMYS.
  * `sb_strain_limit_<g>`: the sagbend bending strain at which that stress reaches the limit, from `sagbend_strain_limit`.
  * `ob_pass_<g>` and `sb_pass_<g>`: utilisation at most 1.
* **API RP 1111 columns (`subsea.pipeline.api_rp_1111_installation.slay_bending_check`).** This is the function the Deckhand tool ports:
  * `api_util_<g>`: the larger of `api_sag_util_<g>` and `api_over_util_<g>`.
  * `api_pass_<g>`: the verdict.
  * `api_sagbend_strain` and `api_overbend_strain`: the strains of that function.

  The check needs inputs that have no default. They are held at the Deckhand tool's example values: ovality 0.5 %, seamless pipe, strain amplification 1, bending safety factor 2, and the overbend above water.
* **SLayConfig columns.** `cfg_overbend_strain`, `cfg_sagbend_strain` and `cfg_sagbend_radius_m` come from `orcaflex.pipelay_analysis.SLayConfig`. It is given the cell's top tension and departure angle, so that its H = T cos θ equals the catenary's H. Do not use these strains: see #6423.
* **Flags and trust.** The 12 pass flags mark boundaries. A lookup whose cell straddles a pass/fail change lists that flag in `flag_boundary` and is not `trusted`; call `slay_cell` there. Of 1,000 random points, 412 fell in such a cell.
* **Accuracy.** Over 1,000 random points (seed 214, log-uniform over the axis ranges), the interpolated value differs from a direct call as follows:

  | Output | Median difference | 99th percentile |
  |---|---|---|
  | overbend strain | 0.21 % | 0.93 % |
  | `ob_util_X65` | 0.37 % | 7.4 % |
  | `api_util_X65` | 0.31 % | 15 % |
  | `sb_util_X65` | 1.5 % | 12.8 % |
  | sagbend strain | 5.2 % | 16.6 % |

  The sagbend strain is 1 / H and OD³ between coarse nodes, so it interpolates poorly. It is a closed form (D w / (2 H)), so compute it directly. One lookup takes about 0.1 ms and one direct call about 0.3 ms.

## What is built

* `src/digitalmodel/lookup/slay_strain.py` holds `slay_cell`, `sagbend_limits`, `build_table`, `invariants` and `lookup_slay`. Each cell calls the module code and repeats no formula for the tabulated values. The cell runs the chain of `installation.pipelay.lay_report.checks` at a given lay tension, instead of a given touchdown distance, and adds `slay_bending_check` and `SLayConfig`. `sagbend_strain_limit` does not depend on R, so it is computed once per (H, OD, depth) and copied to every R.
* `scripts/lookup/build_slay_strain_table.py` builds the table and writes `summary.json` in this folder. The table and the full violation list go to `reports/lookup/slay_strain/`, which git ignores. The table is a 274 MB CSV, a 33 MB Parquet file and a meta JSON.
* `tests/lookup/test_slay_strain_lookup.py` covers:
  * a small grid, where every break must have a known cause;
  * a check that the invariants can fail;
  * the hand cells and the Deckhand cells;
  * refinement at the overbend limit;
  * unusual inputs (NaN, infinity, zero, negative values, NumPy scalars, booleans);
  * the recorded summary.

The sweep tool (`digitalmodel.lookup.table` and `digitalmodel.lookup.invariants`) is unchanged.

## Grid

| Axis | Range | Base nodes | Refined nodes |
|---|---|---|---|
| `R` (m) | 20 to 1,000 | 18 | 36 |
| `depth` (m) | 10 to 3,000 | 12 | 23 |
| `OD` (m) | 0.0603 to 1.524 (2 in to 60 in) | 14 | 19 |
| `H_kN` (kN) | 5 to 10,000 | 19 | 19 |

Table 1: Sweep definition. The base grid has 57,456 cells. Refinement added midpoints (geometric) wherever one of the 12 pass flags flips. After 2 passes it stopped at the 300,000-cell cap, with 298,908 cells. Every flip scores the same, and the sweep accepts tied midpoints in axis order, so the axes are ordered R, depth, OD, H. R, the overbend input, refines first, and H was not refined. Building the base grid takes about 25 s and the refined grid about 2 minutes.

The modules state no range beyond "positive". The axes cover the S-lay part of the Deckhand tool limits (OD 0.01 to 5 m, radius at least 10 D, depth to 4,000 m). Some cells fall outside the tool's range check: a sagbend radius below 10 D appears at low tension and large OD. The module functions accept those cells, and they are tabulated.

Held fixed (`FIXED`, also in `summary.json`):

| Input | Value |
|---|---|
| D/t | 20 |
| Coating | none (bare steel) |
| Steel density | 7,850 kg/m3 |
| E | 207 GPa |
| Seawater density | 1,025 kg/m3 |
| Stinger tip depth | 0 m |
| Ovality | 0.005 |
| Manufacture | seamless |
| Strain amplification | 1 |
| Bending safety factor | 2 |
| Overbend depth | 0 m |
| Overbend analysis | static |

The catenary path uses g = 9.80665 m/s2 and the API path uses g = 9.81 m/s2. Both are the module defaults.

## Invariants

Every invariant runs on all 298,908 cells, or on every neighbouring pair along the named axis.

| # | Invariant | Breaks |
|---|---|---|
| 1 | No NaN or infinite value in any numeric output | 0 |
| 2 | `lay_geometry` overbend strain = D / (2 R) (relative 1e-12) | 0 |
| 3 | `slay_bending_check` overbend strain = D / (2 R) | 0 |
| 4 | `SLayConfig` overbend strain = D / (2 R) | **249,527 (#6423)** |
| 5 | Sagbend radius = H / w, sagbend strain = D / (2 a), and `slay_bending_check` gives the same sagbend strain | 0 |
| 6 | `SLayConfig` sagbend strain = `lay_geometry` sagbend strain | **298,908 (#6423)** |
| 7 | Top tension = H + w × depth | 0 |
| 8-10 | Overbend strain does not rise as R rises (each of the three paths) | 0 |
| 11-15 | Sagbend strain does not rise with H, and does not depend on depth or R | 0 |
| 16-39 | For each grade, the overbend utilisation does not fall with H or depth and does not rise with R. The API utilisation does not rise with H or R and does not fall with depth. | 0 |
| 40 | The overbend utilisation does not rise from X52 to X70 | 0 |
| 41 | The API utilisation does not rise from X52 to X70 | 0 |
| 42 | Each pass flag equals "utilisation at most 1" | 0 |
| 43 | The sagbend flag agrees with `sagbend_strain_limit` (within the root-finder tolerance) | 0 |

Table 2: Invariants. On the base grid, breaks 4 and 6 occur in 31,692 and 57,456 cells. The test asserts that every break is at most half the rounding unit, so it stays green after #6423 is fixed.

Two invariants were deliberately left out, because the physics does not support them:

* The sagbend stress utilisation is not monotone in grade. Above the proportional limit, the Ramberg-Osgood curve (anchored at 0.5 % total strain) gives a higher σ/SMYS for a higher grade at the same strain. On an 84-cell probe grid, 22 high-strain cells (low H) have a higher utilisation for a higher grade.
* The sagbend stress is not monotone in H. A higher H lowers the bending but raises the axial stress. On the same probe grid it rises with H in 18 neighbour pairs and falls in 54.

## Hand checks

H1 worked in full: R 150 m, depth 300 m, OD 0.3239 m, H 500 kN, X65.

* **Pipe.** t = 0.3239 / 20 = 0.016195 m. A_s = π t (D − t) = π × 0.016195 × 0.307705 = 0.0156554 m2. A_o = π D² / 4 = 0.0823970 m2.
* **Weight.** w = 9.80665 × (7850 × 0.0156554 − 1025 × 0.0823970) = 9.80665 × (122.895 − 84.457) = 376.950 N/m.
* **Catenary.** a = 500,000 / 376.950 = 1,326.43 m. ε_sag = 0.3239 / (2 × 1,326.43) = 1.22094e-4. ε_over = 0.3239 / 300 = 1.07967e-3.
* **Tension.** T_top = 500 + 376.950 × 300 / 1000 = 613.085 kN. ε_axial = 613,085 / (207e9 × 0.0156554) = 1.89184e-4.
* **Overbend.** U = (1.07967e-3 + 1.89184e-4) / 0.0025 = 0.50754.
* **API RP 1111.**
  * p = 1025 × 9.81 × 300 / 1e6 = 3.01658 MPa.
  * P_y = 2 × 450 × 0.05 = 45 MPa.
  * P_e = 2 × 207,000 × 0.05³ / 0.91 = 56.8681 MPa.
  * P_c = P_y P_e / sqrt(P_y² + P_e²) = 35.2883 MPa.
  * g = 1 / 1.1. ε_b = 0.025.
  * Sagbend U = (2 × 1.22094e-4 / 0.025 + 3.01658 / (0.7 × 35.2883)) × 1.1 = 0.145076.
  * Overbend U = (2 × 1.07967e-3 / 0.025) × 1.1 = 0.0950107.
  * api_util = 0.145076.
* **Sagbend stress (elastic: the Ramberg-Osgood plastic term, (σ/SMYS)^25 with σ/SMYS below 0.1, is negligible here).**
  * p = 1025 × 9.80665 × 300 = 3.01554 MPa.
  * Axial stress = (500,000 − 3.01554e6 × 0.0823970) / 0.0156554 = 16.0665 MPa.
  * Hoop stress = −3.01554 × 0.3239 / (2 × 0.016195) = −30.1554 MPa.
  * σ_b = 207,000 × 1.22094e-4 = 25.2735 MPa.
  * von Mises on the tension side = sqrt(41.340² + 30.155² + 41.340 × 30.155) = 62.1689 MPa.
  * U = 62.1689 / (0.87 × 450) = 0.158797.

| Cell | R, depth, OD, H, grade | Hand values | Table, relative difference |
|---|---|---|---|
| H1 | 150, 300, 0.3239, 500, X65 | as above (8 values) | at most 3.6e-6 |
| H2 | 100, 1000, 0.508, 1000, X70 | w 927.235, a 1078.48, ε_sag 2.35518e-4, ε_over 2.54e-3, T_top 1927.23, ob 1.03028 (FAIL), api 0.448915, sb 0.267842 | at most 4.0e-6 |
| H3 | 20, 300, 0.3239, 200, X65 | a 530.574, ε_over 8.0975e-3, ob 3.27764 (FAIL), api 0.71258 (overbend governs), sb 0.203251 | at most 1.6e-6 |
| H4 | 200, 3000, 0.4064, 2000, X70 | w 593.430, ε_sag 6.02925e-5, T_top 3780.29, ob 0.650732, api 1.28988 (FAIL, pressure governs), sb 0.65139 | at most 3.6e-6 |
| H5 | 40, 10, 0.0603, 5, X52 | w 13.0646, ε_sag 7.87797e-5, ε_over 7.5375e-4, ob 0.389966, api 0.06633, sb 0.0814519 | at most 1.6e-6 |
| H6 | 175, 2000, 1.2192, 1500, X70 | w 5340.87, ε_sag 2.17053e-3, ε_over 3.48343e-3, ob 1.38842, api 1.04739 | at most 3.4e-6 |

Table 3: Hand calculations against table nodes. They were computed from the formulas above, without digitalmodel, and are written to 6 significant figures.

In H6 the sagbend strain is past the proportional limit. The elastic hand value there (σ_b 449 MPa, von Mises 483 MPa, U 1.145) is an upper bound. The module's Ramberg-Osgood curve gives 462.3 MPa and U 1.096, so the hand value is not compared.

## Deckhand tool check

The Deckhand MCP tool `slay_strain` ports `slay_bending_check` (its `portedFrom`). It was called by JSON-RPC at `https://www.aceengineer.com/api/mcp` for 15 table nodes:

* All four grades appear.
* OD runs from 0.0603 to 1.524 m and depth from 10 to 3,000 m.
* PASS and FAIL cells are both included, among them two FAIL cells and one with zero allowable sagbend strain.

Each call used the cell's sagbend radius a and stinger radius R, t = D / 20, the grade's SMYS and the fixed API inputs. The server commit was `c6f946f914a353106bfc9ce883aae396c6fa74b7`; the responses are in `tests/lookup/data/slay_strain_deckhand_cells.json`.

The tool's sagbend and overbend strains and utilisations equal the table's to the last bit (largest relative difference 0). PASS/FAIL agrees at 15 of 15 nodes.

## Sources

| Value | Use | Sources checked | Status |
|---|---|---|---|
| Overbend strain limits, static (Criterion I): X70 0.270 %, X65 0.250 %, X60 0.230 %, X52 0.205 %. Dynamic (II): 0.325, 0.305, 0.290 and 0.260 % | `ob_util_<g>` | DNV-OS-F101 (October 2013), Sec. 13 G300, Table 13-5, p. 215 (public PDF at rules.dnv.com). Yu, Choi, Lee, Do and Kim (2013), Int. J. Naval Archit. Ocean Eng. 5:598-613, Table 5, p. 605, doi:10.2478/IJNAOE-2013-0156 | Confirmed, 2 sources. G300 is informative commentary of the 2013 edition. Later DNV-ST-F101 editions were not checked (subscription). |
| Sagbend equivalent stress below 0.87 times yield | `sb_util_<g>` | DNV-OS-F101 (2013) Eq. (13.17), "0.87 times f_y". Yu et al. (2013) p. 605, "87 % of SMYS" | Confirmed, 2 sources. DNV uses f_y (derated characteristic yield) and the module uses SMYS. |
| SMYS 360, 415, 450 and 485 MPa for X52, X60, X65 and X70 | sections, API check | Yu et al. (2013) Table 7 uses 450 MPa (391.5 = 450 × 0.87). DNV-OS-F101 (2013) Table 13-4 converts from ksi: 358, 413, 448 and 482 MPa, and notes that the values differ slightly from the metric ones. API 5L itself was not read (paid). | **Assumed** (the module's API 5L PSL2 metric values; no second primary source) |
| API RP 1111 (2009) 4.3.2.2 terms: f_c 0.7 (seamless/ERW), g = 1 / (1 + 20 δ), ε_b = t / (2 D), P_y, P_e, P_c | API columns | Module and Deckhand tool text only; the standard was not read (paid) | **Assumed** |
| E 207 GPa, ν 0.3, steel 7,850 kg/m3, seawater 1,025 kg/m3, g 9.80665 / 9.81 m/s2 | all | Module defaults | **Assumed** |
| Ovality 0.5 %, f_1 2, SAF 1 | API columns | User inputs (the Deckhand tool's example), not code values | Choice, not a code value |

Table 4: Sources. Values only are quoted; no licensed text is reproduced.

## Limits

* The table holds one wall ratio (D/t 20) and bare steel pipe. A coated pipe has a different w, and so a different sagbend radius, top tension and pressure term. For other pipe, call `slay_cell` with a changed `FIXED`, or build a new table.
* The catenary is natural: it has no bending stiffness. The lay report and `lay_geometry` say the same, and touchdown bending can be underestimated.
* The overbend check takes the wall force as the top tension (the stinger near the surface). Roller loads, strain concentration and dynamics are not included. Only static Criterion I is tabulated.
