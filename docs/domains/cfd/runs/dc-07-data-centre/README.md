# DC-07: air-cooled data centre, rack-rear temperatures (ladder rung 7)

**Answer.** The rung is unresolved; the measured discrepancies are large. On the fine grid (1 328 835 cells) the twelve rack-3 rear temperatures differ from the 2-hour measured means by a mean absolute 2.46 K and at most 8.13 K, against a band of 1.5 K per sensor. No sensor passes the interval rule. Ten of the twelve three-grid sequences oscillate (8) or diverge (2), so their numerical uncertainty is not established. The ladder's three-grid method also needs a constant refinement ratio of at least 1.3. These grids refine by 1.499 and then 1.341 (cells^1/3), so the ratio is not constant. The method also needs an observed order near the formal order (these runs use first-order upwind convection), a justified conversion from the GCI to a standard uncertainty, and the input and sensor-placement uncertainties; none is supplied here. Every ladder test is therefore unresolved, on these grids or any others, until that evidence exists. Two local diagnostics, which are not ladder verdicts, bound the result. With the grid convergence index on these unequal-ratio grids, where the three grids converge monotonically, 2 sensors fail (20U and 36U) and 10 are unresolved. Substituting 3 x the grid spread at the other sensors gives 4 fail (adding 24U and 26U) and 8 unresolved. The mean bias is -2.01 K against a 0.5 K band; this test is unresolved, because the sensor accuracy alone gives k u_D = 1.15 K. At 20U the error exceeds 1.5 K plus the monotone-grid diagnostic uncertainty; at 38U it does so only with the 3 x spread uncertainty, so the 38U uncertainty is not established. The model is too cold where the measured exhaust is hottest (34U to 42U, up to -8.13 K at 38U).

Porting error is not excluded. With the authors' own inputs, the rebuilt medium grid and the authors' mesh, both run here with the same new steady solver set-up, differ by at most 0.73 K at every sensor (mean -0.08 K). That is a mesh sensitivity check only: a translation error shared by both runs would survive it, and port fidelity stays open until a converged, like-for-like comparison with the authors' solver is run. The authors' own published CFD line, a transient mean, also misses the measurements (mean absolute 1.97 K, max 5.52 K, on the 11 sensors it covers, 20U to 40U; it ends 56.9 mm below 42U). The cooler's own log points to a cause, which is suspected but not established. It shows the return air 4.62 K above the supply. That is about twice the rise the 2 kW Table 1 load gives at the modelled cooler flow, and the CFD return air (23.04 degC) is 2.55 K below the logged 25.59 degC.

Rung 7 of the [thermal-enclosure validation ladder](https://github.com/vamseeachanta/llm-wiki/pull/1197) (`wikis/engineering/wiki/concepts/thermal-enclosure-cfd-validation-ladder.md`). Inputs: [case.yaml](case.yaml). Generated tables: [results.md](results.md). Full numbers: [results.json](results.json). Driver: `scripts/cfd/heat_transfer/dc07_data_centre.py`.

## 1. Why rung 7

The rung before this, rung 4 (HT-00c, Elenbaas and Bar-Cohen and Rohsenow), is in digitalmodel PR #5835. The next two rungs have no public benchmark data:

| Rung | Study | Data | Why not taken |
|---|---|---|---|
| 5 | Souare et al., ESTC 2018, doi 10.1109/ESTC.2018.8546346 (JEDEC still-air chamber) | Figures in an IEEE conference paper; Crossref lists no open licence | No tabulated or open data |
| 6 | Seker et al., ELECO 2019, doi 10.23919/ELECO47770.2019.8990614, with CIGRE TB 830 | Figures in an IEEE conference paper (no open licence); CIGRE TB 830 is sold | No open data |
| 7 | Kuzay et al., Data in Brief 45:108587 (2022), doi 10.1016/j.dib.2022.108587 | CC BY 4.0 paper (PMC9508504) and CC BY 4.0 data, Zenodo 7035829 | Taken |

Table 1. Choice of rung (Crossref licence fields checked 22 Dec 2026).

## 2. Agreement band, fixed before the comparison

The band is the ladder's rung 7 band. The uncertainty is this PR's own screening rule, not the ladder method's full validation uncertainty: the method also calls for input and probe-placement uncertainty and a justified GCI conversion factor, which are not supplied here. A fuller u_val can only be larger, so it could turn the two fails into unresolved, never into passes.

- Each sensor: |E| + k u_val <= 1.5 K, with k = 2.
- Mean bias over the sensors: |E| + k u_val <= 0.5 K.
- u_val = sqrt(u_num^2 + u_D^2). u_num is half the three-grid GCI of the temperature rise above the supply (factor 1.25, order capped at 2), combined with the iterative half-range over the last 1 000 iterations. Halving the GCI to a standard uncertainty is a screening assumption with no cited basis.
- Only a monotone three-grid sequence gives u_num. When the sequence oscillates or diverges (R = (medium - fine)/(coarse - medium) negative, or at least 1), the numerical uncertainty is not established and the test is unresolved, as the ladder method requires. The 3 x spread of such a sequence is reported as a diagnostic and gives no verdict. u_D combines the sensor accuracy as a rectangular bound (±1 K, so 0.577 K) with the standard error of the 2-hour mean.
- The paper does not state the sensor accuracy. ±1 K is the ladder's assumption. ±2 K, a figure quoted for the APC AP9335T on the vendor's forum (not a data sheet), is reported as a sensitivity. At ±2 K every sensor test is unresolved, because k u_D = 2.31 K > 1.5 K.
- Every ladder test (each sensor, the bias and the rung) is "unresolved" in this record. The ladder's three-grid method needs: a constant refinement ratio of at least 1.3 ("constant" is taken locally as the two ratios agreeing within 1 %); monotone convergence, 0 < R < 1 with R = (medium - fine) / (coarse - medium); an observed order near the formal order before a GCI; a justified GCI-to-standard-uncertainty conversion; and the input and placement uncertainties. The driver checks only the first two and records the rest as missing in `ladder_unresolved_because` (results.json). A constant-ratio grid set alone therefore gives no ladder verdict: with first-order upwind convection, an observed order of 5.4 capped at 2 does not show convergence at the scheme's order.
- Two local diagnostics are reported beside the ladder verdict and are not ladder verdicts: the monotone-grid diagnostic applies the GCI above to these grids whatever their ratios, where 0 < R < 1; the spread diagnostic also uses 3 x the grid spread where the grids are not monotone. Neither has the ladder's input or placement terms.
- Input uncertainty (Table 1 loads and flows, cooler flow and supply temperature) and probe-placement uncertainty are not included.

## 3. Source data used

- Kuzay, M., Dogan, A., Yilmaz, S., Herkiloglu, O., Atalay, A.S., Cemberci, A., Yilmaz, C. and Demirel, E. (2022). Numerical and experimental dataset for a retrofitted data center. *Data in Brief* 45:108587. **Table 1** (rack layout and working scenario: ten active servers, 1 999 W, 0.3063 m3/s in total) gives the server heat and air flow. Section "Experimental Study" and **Fig. 4** give the sensors (APC, at the rear door of rack 3, NetBotz monitor, 0.1 Hz). Section "Numerical Study" gives the model (buoyantPimpleFoam, SST, porous servers, open-box servers, black-box in-row cooler). The paper states maximum and mean errors of 1.6 and 0.47 degC for the retrofitted design.
- Zenodo 7035829 (CC BY 4.0), the record the paper names. Files used: `data.tar.xz` (md5 2e93…2954): `retrofittedDesign/netbotz_sensor_values_door_closed_temperature.txt` (measured), `inrow_cooler_sensor_door_closed.txt` (cooler log), `Plots/retrofittedDesign/exhaust_temp.csv` (published means) and `Plots/retrofittedDesign/data.csv` (the authors' CFD line). Also `experimentalScenarios.tar.xz` (md5 7e76…0a50): the OpenFOAM 8 case `retrofittedDesign/case` with its mesh, `fvOptionsInclude`, boundary conditions and `CRACConfigs`. The sensor line (x = -10.81 m, y = 9.80 m, from z = 0.33 m) comes from the README of `fictiousScenarios.tar.xz`.
- The related paper (Case Stud. Therm. Eng. 36:102228) was not opened.

Data findings, recorded and not corrected:

1. The log has 12 rack-3 rear sensors (20U to 42U in steps of 2U); the paper says 11. All 12 are used.
2. The two temperature columns of `exhaust_temp.csv` appear swapped. The "Previous Design" column matches the door-closed (retrofitted) log within 0.91 K at every sensor (mean absolute 0.30 K). The "Retrofitted Design" column matches neither log (4.21 K max against the door-closed log). The authors' plotting script `c2.py` also plots each design's experiment from the other design's column.
3. From the files, the authors' CFD line misses the door-closed log by 5.52 K max and 1.97 K mean absolute (bias -0.35 K, 6 of 11 within 1.5 K), not the 1.6 K and 0.47 K stated in the paper. `data.csv` ends at 1.900 m above z0 (1 001 points); the 42U sensor is at 1.957 m, 56.9 mm higher, so the line gives no value there and that sensor is left out of this comparison and its denominator.
4. `fvOptionsInclude` does not match Table 1. It runs rack 3 row 33 at 322 W where Table 1 has row 35 at 210 W. It also gives heat per unit volume computed on a nominal 0.0557 m3 server, so on the mesh zones (0.0446 m3) it injects 1 687.5 W, not 1 999 W.
5. The cooler log over the same 2 hours shows a supply of 20.97 degC, a return of 25.59 degC and a cooling output of 4.04 (labelled kWh). The air flow is logged as 8.07, labelled L/s. The case uses 0.812 m3/s. At 0.812 m3/s, 1 999 W raises the air by about 2.1 K, not the 4.62 K logged.
6. Table 1 gives rack 4 row 38 a 2U server, but its zone in the authors' mesh spans 53.7 mm in height (about 1.2U), with 0.0223 m3 against 0.0446 m3 for the 2U server at rack 4 row 34. The driver keeps the archived zone and does not use the Table 1 height, so that server has half the cells of a 2U zone (864 against 1 728 on the fine grid).

## 4. Set-up

| Item | Value |
|---|---|
| Solver | buoyantSimpleFoam, ESI OpenFOAM v2606 (the version of rungs 1, 3 and 4), steady RANS k-omega SST. The authors ran buoyantPimpleFoam (transient, OpenFOAM 8) and averaged from 50 s to 500 s. |
| Air | Perfect gas, M = 28.9 kg/kmol, cp = 1 000 J/(kg K), Sutherland (As 1.4584e-6, Ts 110.33 K), Prt 0.85, p = 1e5 Pa (the authors' values) |
| Cooler | Supply 0.812 m3/s at 294.12 K through `inrowOutlet` (intensity 0.5, mixing length 0.0372 m); return `inrowInlet` at fixed p_rgh. Both from the authors' case. |
| Servers (main case) | Table 1 loads and flows on the archived geometry: absolute heat in W (`scalarSemiImplicitSource`) and a fixed velocity Q / A_zone (`vectorFixedValueConstraint`). The heat is exact on every grid; the velocity constraint sets the nominal flow, and the actual face flux through each server was not checked. Zone sizes are the authors' (data finding 6). Rack 3 row 33 is idle, with the Darcy-Forchheimer coefficients of row 37 (the same 2U server type). |
| Idle servers and rack doors | The authors' Darcy-Forchheimer coefficients, scaled by (authors' zone volume / grid zone volume) so that the total resistance does not change when a 10 mm door occupies one grid cell |
| Walls | Adiabatic, no slip, wall functions (nutUWallFunction, alphatJayatillekeWallFunction), as the authors' case |
| Schemes | First-order upwind for U, h, k and omega, as the authors' case; relaxation 0.3 (p_rgh) and 0.5 |
| Iterations | 4 000 per grid. Sensor values are the mean of the last 1 000 iterations; the largest change between the last two 1 000-iteration windows is 0.097 K on the three grids, 0.114 K for the medium run with the authors' inputs and 0.549 K for the authors'-mesh run (two 500-iteration windows; results.md, Table 1). |
| Partition | hierarchical 3 x 2 x 1 (6 ranks) |

Table 2. Set-up.

**Grids.** The authors' mesh came from a snappyHexMesh script that is not published, so it cannot be regenerated at other densities. The driver reads that mesh once and keeps its geometry, then rebuilds it on uniform Cartesian grids:

- Fluid region: a grid cell is fluid if its centre lies in one of the authors' cells. The test treats each of those cells as a cube of its own volume, enlarged by 25 % because snapped cells are not exact cubes.
- Walls: an internal face becomes a wall baffle when the authors' wall faces cover at least half of it. These are the server plates, rack side panels, the separator above the racks and the room furniture.
- Zones: the authors' 72 cell zones, by cell centre. A zone thinner than a cell keeps its nearest layer.
- Cleanup: pockets sealed off by the walls are removed.

Vertical spacing is one rack unit (44.45 mm) divided by 1, 1.5 and 2, anchored at the rack base. Horizontal spacing is 1.5 times the vertical.

| Grid | Cells | Spacing x, y, z (mm) | Ratio to the next coarser (cells^1/3) | Fluid volume (m3) | Baffle faces | Sealed cells removed | Solver time (s) |
|---|---:|---|---:|---:|---:|---:|---:|
| coarse | 163 843 | 66.8, 67.1, 44.5 | | 32.642 | 10 796 | 30 | 423 |
| medium | 551 449 | 44.3, 44.8, 29.6 | 1.499 | 32.412 | 26 332 | 212 | 1 843 |
| fine | 1 328 835 | 33.4, 33.2, 22.2 | 1.341 | 32.703 | 55 164 | 535 | 4 501 |
| authors (mesh check) | 2 522 282 | snappyHexMesh | | 32.262 | | | 4 314 (1 500 iterations) |

Table 3. Grids. The authors' mesh fails one checkMesh test in v2606 (270 faces with skewness up to 13.7) and runs.

The heat balance closes within 0.51 % on every Cartesian grid and within 0.86 % on the authors' mesh. The check is cooler heat against server heat; the walls are adiabatic. The stored runs give the cooler heat as cp x (mean return mass flow) x (mean return - supply) over the final window. The heat leaving over the window is cp x the mean of the per-iteration products, which differs by cp x the covariance of mass flow and return temperature; the stored means cannot recover it, and the driver now uses the products.

## 5. Comparison

| U | Measured (degC) | coarse | medium | fine | E fine (K) | Grid status | R | k u_val (K) | Verdict | Monotone-grid diagnostic | Spread diagnostic |
|---:|---:|---:|---:|---:|---:|---|---:|---:|---|---|---|
| 20 | 24.71 | 21.50 | 21.83 | 21.94 | -2.77 | monotone | 0.320 | 1.17 | unresolved | fail | fail |
| 22 | 25.06 | 23.38 | 23.22 | 23.73 | -1.32 | oscillatory | -3.243 | n/a (1.93) | unresolved | unresolved | unresolved |
| 24 | 24.56 | 25.12 | 24.98 | 25.09 | 0.53 | oscillatory | -0.781 | n/a (1.23) | unresolved | unresolved | fail |
| 26 | 23.74 | 25.31 | 25.18 | 25.05 | 1.31 | divergent | 1.020 | n/a (1.38) | unresolved | unresolved | fail |
| 28 | 25.19 | 25.35 | 25.22 | 24.20 | -0.99 | divergent | 7.986 | n/a (3.64) | unresolved | unresolved | unresolved |
| 30 | 24.37 | 24.57 | 25.21 | 25.20 | 0.82 | oscillatory | -0.015 | n/a (2.22) | unresolved | unresolved | unresolved |
| 32 | 25.30 | 25.04 | 24.22 | 24.28 | -1.02 | oscillatory | -0.075 | n/a (2.72) | unresolved | unresolved | unresolved |
| 34 | 32.95 | 29.17 | 26.07 | 26.08 | -6.87 | oscillatory | -0.004 | n/a (9.37) | unresolved | unresolved | unresolved |
| 36 | 31.48 | 28.68 | 29.39 | 29.57 | -1.91 | monotone | 0.253 | 1.29 | unresolved | fail | fail |
| 38 | 33.30 | 24.94 | 25.32 | 25.16 | -8.13 | oscillatory | -0.422 | n/a (1.66) | unresolved | unresolved | unresolved |
| 40 | 27.39 | 25.25 | 26.35 | 26.20 | -1.19 | oscillatory | -0.138 | n/a (3.51) | unresolved | unresolved | unresolved |
| 42 | 28.63 | 25.50 | 26.30 | 25.99 | -2.64 | oscillatory | -0.388 | n/a (2.66) | unresolved | unresolved | unresolved |

Table 4. Rack-3 rear temperatures against the 1.5 K band (k = 2, ±1 K sensor). Measured values are 2-hour means (721 samples at 0.1 Hz; standard deviations 0.03 to 0.27 K). Every ladder verdict is unresolved: the refinement ratios 1.499 and 1.341 are not constant. R = (medium - fine) / (coarse - medium) of the temperature rise; the monotone-grid diagnostic needs 0 < R < 1 and is otherwise unresolved. In brackets: k u_val with the 3 x spread fallback, which the spread diagnostic uses where the grids are not monotone (24U: 3 x 0.137 = 0.41 K; 26U: 3 x 0.251 = 0.75 K). Neither diagnostic is a ladder verdict. U_num and the ±2 K sensitivity are in results.md, Table 3. At 38U the error (8.13 K) exceeds 1.5 K + k u_val (3.16 K) only with the spread uncertainty; its grids oscillate (R = -0.42), so the monotone-grid diagnostic is unresolved too.

![Temperature along the sensor line](profiles.png)

Figure 1. Temperature along the rack-3 rear line, three grids, the mesh check (authors' mesh, their inputs), the authors' published CFD line and the measurements.

| Temperature set | Bias (K) | Mean abs error (K) | Max abs error (K) | Sensors within 1.5 K |
|---|---:|---:|---:|---:|
| fine grid, Table 1 inputs | -2.01 | 2.46 | 8.13 | 7 of 12 |
| medium grid, Table 1 inputs | -1.95 | 2.40 | 7.97 | 6 of 12 |
| coarse grid, Table 1 inputs | -1.91 | 2.32 | 8.35 | 4 of 12 |
| medium grid, authors' fvOptions (1 687.5 W) | -2.71 | 2.80 | 9.17 | 4 of 12 |
| authors' mesh, authors' fvOptions (mesh check) | -2.63 | 2.70 | 8.44 | 4 of 12 |
| authors' published CFD line (OpenFOAM 8, transient mean) | -0.35 | 1.97 | 5.52 | 6 of 11 |

Table 5. Error of each set against the measured means, before uncertainty. The authors' line ends below 42U, so it is compared on 11 sensors; every run here covers all 12.

**Reading the result.**

- Grid. Coarse to fine moves the bias by 0.11 K and the mean absolute error by 0.14 K. Single sensors move by up to 1.15 K, except 34U, which moves by 3.09 K. The sensors sit on steep gradients at the edges of server exhaust jets, so 10 of the 12 show no monotone order (8 oscillate, 2 diverge); their numerical uncertainty is not established. Only 20U and 36U converge monotonically. The grids refine by 1.499 and then 1.341, not by a constant ratio, so no ladder test can be resolved on them. The missing evidence is a grid set with a constant ratio, an observed order near the formal order, a justified GCI conversion, and the input and placement uncertainties. As diagnostics only: the GCI on these grids gives 20U and 36U as failures; the 3 x spread substitute leaves 8 unresolved and adds 24U and 26U.
- Mesh sensitivity, not port fidelity. With the authors' inputs, the medium Cartesian grid and the authors' mesh agree within 0.73 K at every sensor (mean -0.08 K). Both runs use the same new steady solver set-up, so a translation error shared by both would survive this comparison. The largest difference, -0.73 K at 38U, is at the least settled sensor of the authors'-mesh run (drift +0.549 K between its last two 500-iteration windows, against -0.058 K over 1 000-iteration windows on the medium grid); over the previous windows the difference there is -0.12 K, and the largest previous-window difference is 0.44 K at 30U. The windows also differ in length. Port fidelity stays open until a converged, like-for-like comparison is run. The difference between this steady run and the authors' transient mean is 0.02 to 5.33 K at the 11 sensors their line covers, largest at 36U and 26U, where their curve has peaks the steady run does not have. Their averaging window is 450 s; this rung has not run the transient.
- Inputs. Changing from the authors' file to Table 1 (+311.5 W, row 35 instead of row 33) warms 36U by 3.78 K and 38U to 42U by 1.20 to 1.30 K, and cools 34U by 2.47 K. Neither input set reaches the measured 33.30 degC at 38U or 28.63 degC at 42U.
- Energy. Every run returns 22.7 to 23.1 degC air to the cooler against 25.59 degC logged. Together with finding 5, this suggests that more heat enters the room than Table 1 lists, or that less air passes the cooler. That would explain a model that is too cold at the top of the rack. It is not established: the cooler's flow reading and the heat from the idle equipment are not documented. DC-07b ([results](../dc-07b-cooler-boundary/results.md)) set the cooler boundary from the log, but none of its eight runs closes its heat balance within 1 % (-1.11 % to -29.64 %), so they are kept as failed diagnostics and give no comparison with the measurements.

**Not done.** A transient buoyantPimpleFoam run with the authors' averaging window. The previous (door-open) design, which has its own data and mesh in the same record.

## 6. Reproduce

```bash
cd scripts/cfd/heat_transfer
python dc07_data_centre.py fetch    --root DIR      # Zenodo 7035829, md5 checked
python dc07_data_centre.py geometry --root DIR      # reads the authors' mesh (about 1 min)
for g in coarse medium fine; do python dc07_data_centre.py mesh --root DIR --grid $g; done
for g in coarse medium fine; do python dc07_data_centre.py run --root DIR --grid $g; done
python dc07_data_centre.py run --root DIR --grid medium  --variant authors_file
python dc07_data_centre.py run --root DIR --grid authors --variant authors_file --iterations 1500
python dc07_data_centre.py reduce --root DIR        # writes results.json, results.md and profiles.png; refuses unless all five benchmark runs exist
python dc07_data_centre.py retable --root DIR       # stored runs and decisions kept, authors' line read again (no run folders needed)
python dc07_data_centre.py recompare --root DIR     # comparison only, from the stored results.json (needs data.tar.xz)
```

`reduce` and `recompare` write nothing here unless each of the five run names holds a record of its own variant and grid, its manifest shows the case.yaml iteration count (4 000 Cartesian, 1 500 authors' mesh) and, in `reduce`, its probe file rows have 211 columns (iteration, 12 sensors, 198 line points) and, over both averaging windows, hold each iteration every 10 exactly once and in order, ending at that count (repeated rows from a restart, gaps and reordering are refused). In `reduce`, a sensor sample in either window that is unset (OpenFOAM writes -VGREAT, -1e300, for a probe outside every cell) or not finite stops that run; it is never averaged. Each stored record must hold 12 sensor values, 12 half-ranges, 12 drifts and 198 line values, every one a finite number of magnitude at most 1 000, except that a line value is null where its point lies outside the mesh. A run made with any other `--iterations` value is a smoke run. On any refusal `reduce` writes the problem messages and the runs whose probe files were read to `DIR/results.partial.json` and fails. A run whose probe file is refused is not in that file; a run read but then refused by the record checks (iterations, cells, slot, value counts or readings) is kept there with its problem listed. In `reduce`, a case whose `case_setup.json` is not exactly this driver's record for its variant and grid (a DC-07b run, which adds `dc07b_variant`, or an extension) is refused before it is read. Every manifest needs a finite, non-negative `solver_wall_s`, and the measured log must hold exactly the twelve configured units in case.yaml order. The tables and the figure are made before `results.json` and `results.md` are replaced, and an undefined grid ratio R (medium equal to coarse) is stored as null and shown as n/a. `retable` keeps every stored decision: it never recomputes R or a verdict from the 6-figure stored values.

Raw fields and meshes stay under `DIR`; only the reduced files here are kept. Total solver time on 6 ranks of a shared 20-core aarch64 host was 3.7 h. `tests/cfd/test_dc07_data_centre.py` checks the mapping, the source terms, the interval rule, the grid-order gate, the authors'-line coverage, the mesh-directory and run-case ownership (a DC-07 record with the same grid and variant), the refusal of an incomplete reduction and the stored record without running OpenFOAM.

The builder replaces an existing `mesh-<grid>` directory only if it carries the `.dc07_mesh` marker it writes first for the same grid; any other directory under that name stops the build untouched.

The first set of Cartesian runs is not kept. `subsetMesh -patch` had written the exposed faces as an `empty` patch, which left the mesh with no solution directions, so the momentum equation was never solved. The builder now turns that patch into a wall and stops if checkMesh does not report three solution directions; a test covers it.
