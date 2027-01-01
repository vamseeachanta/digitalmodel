# SW-01: LV switchboard compartment, Joule-heated busbars, natural convection and radiation

**Result: calculation comparison, mid-height criterion missed.** This is a comparison with the IEC TR 60890 calculation method, not with measurements. One open measured data set with geometry was found, Barrett's thesis [9]: one operating point of a different busbar zone, loading and set of measurement positions, so it is described but not used (Section 6).

At 145 W of busbar loss, the fine-grid air temperature rise at mid-height is **10.44 K**. The IEC TR 60890 calculation gives **14.41 K**, so the CFD value is 27.5 % lower. The proposed limit is 25 %, so the criterion is missed. At the top of the enclosure the CFD rise is **20.89 K** against 19.01 K, or 9.9 % higher.

The calculated numerical uncertainty of the mid-height rise is 1.7 %, against a limit of 5 %, but it is **not verified**: the stored results do not record the final window of each run, so they cannot show that every monitor was averaged over the same last 500 iterations (Section 4). The heat balance is **not established**: the stored outer losses are estimates from patch-mean temperatures, which do not bound the actual error, and the per-face flux histories needed for the integrated loss were not kept (Section 4).

**What the miss tells us (Section 7).** No measurements are available for this geometry. The measurements of Fjeld et al. [12] give a top-to-mid ratio of about 1.3 in a populated enclosure. In their empty cuboid, distributing the sources over the height gave c = 1.25. They obtained a value near 2 with sources high in the enclosure. The SW-01 bars span most of the height. The cause of the fine-grid ratio of 2.00 remains unknown.

On the coarse grid, raising bar emissivity increased the radiated share of the heat from 17 % to 48 % to 61 %. Both air temperature rises fell, and so did the top-to-mid ratio (2.16, 1.95, 1.78, Table 6). These runs do not support attributing the stronger stratification to radiation. The effect of grouping the three bars in the centre remains untested.

| Criterion (proposed in case.yaml) | Limit | Fine grid | Verdict |
|---|---|---|---|
| Mid-height air rise against IEC TR 60890 | within 25 % | −27.5 % (−24.7 to −30.2 % over the k reading band) | missed |
| Numerical uncertainty of the mid-height rise | at most 5 % | 1.7 % calculated; final window of the stored runs not recorded | not verified |
| Heat balance, all grids | within 1 % | not established; patch-mean estimates +0.73 %, −0.77 %, +0.17 % (not a bound) | not established |

Table 1. Verdict.

## 1. Case

A generic closed sheet-steel enclosure, 0.6 m wide, 0.6 m deep and 1.0 m high, stands free on the floor. It has no ventilation openings and no horizontal partitions. Inside are three vertical copper phase bars at 100 mm pitch, with flat faces towards each other. No device, client design or project drawing lies behind the geometry.

Air and copper are solved together with `chtMultiRegionSimpleFoam` (OpenFOAM v2606), k-ω SST with resolved walls. Radiation is exchanged between every inner surface by view factors.

| Item | Value | Status |
|---|---|---|
| Enclosure, w × d × h | 0.6 × 0.6 × 1.0 m; sheet 2.000 mm, 50 W/m/K | generic; sheet values assumed |
| Bars | three, 60 × 10.000 mm, 0.9 m long, 50 mm clear of floor and roof; pitch 100 mm | generic |
| Bar current; loss | 1 250 A; 48.35 W per bar, **145.05 W** in total | computed: annealed-copper resistivity at 70 °C, skin and proximity effects left out |
| Ambient | 35 °C | daily average of IEC 61439-1 service conditions |
| Outside, vertical faces | h = 2.61 W/m²/K; emissivity 0.9 to the room | h from the Churchill and Chu correlation at the solved wall temperature (two coarse passes); emissivity assumed |
| Outside, roof | h = 3.81 W/m²/K; emissivity 0.9 | h from the hot-plate-facing-up correlation, L = area/perimeter |
| Floor | adiabatic | as the calculation, which does not count the floor |
| Emissivity inside | enclosure 0.9; bars 0.5 | assumed; bar value varied, Table 6 |
| Copper | 390 W/m/K | assumed |

Table 2. Set-up. All values are in `case.yaml`.

The bar loss is fixed at the value for a 70 °C conductor. The bars run at 88 to 91 °C (mean to maximum, Table 4), where the resistance is 5.9 % to 6.9 % higher (computed: (1 + 0.00393 × 68)/(1 + 0.00393 × 50) = 1.059 at 88 °C and (1 + 0.00393 × 71)/(1 + 0.00393 × 50) = 1.069 at 91 °C). The case keeps the power fixed so that the calculation and the CFD use the same input.

## 2. IEC TR 60890 calculation (values only)

| Step | Clause or table | Value | Source |
|---|---|---|---|
| Effective cooling surface A_e = Σ A_o × b | 5.3.2 (2022); Table 1, formula (1) | 0.36 × 1.4 + 2.4 × 0.9 = **2.664 m²** (computed) | b from Table 3 [1], also [3] |
| A_e > 1.25 m², no openings: x | Table 1 | 0.804 | [1], [3] |
| Factor d, no partitions | Table 4 | 1.00 | [1] |
| Enclosure constant k at 2.664 m² | Figure 3 | **0.2636 ± 0.01** (read from the curve at 0.5 m² steps, 0.28 at 2.5 m² and 0.23 at 3.0 m², then interpolated) | [1] |
| Δt_0.5 = k d P^x | 5.3.3; formula (2) | 0.2636 × 1.00 × 145.05^0.804 = **14.41 K** (computed; 13.87 to 14.96 K over the reading band) | |
| Height/base factor f = h^1.35 / A_b | 5.3.4 a) | 1.0^1.35 / 0.36 = 2.78 (computed) | [2] |
| Temperature distribution factor c at f = 2.8, all sides free | Figure 4 | **1.3185**: assumed. Figure 4 was not available; the value is from a forum post | [4] |
| Δt_1.0 = c Δt_0.5 | 5.3.4; formula (3) | **19.01 K** (computed) | |
| Profile | 5.3.5.2 | straight line through Δt_0.5 and Δt_1.0; below 0.5 h the curve flattens towards zero near the floor and the method gives no value there | [1], [2] |

Table 3. Calculation. Clause numbers are those of the 2022 edition unless a table or figure of the 2014 edition is named.

**Check on c.** ABB's worked examples, which apply the method with the vendor's tool, give top-to-mid ratios of 1.41 and 1.34 (computed from their published temperatures at 25 °C ambient [5]: (49 − 25)/(42 − 25) = 1.412 and (46.7 − 25)/(41.2 − 25) = 1.340). Both are close to the assumed 1.32 and well below the CFD value of 2.00.

## 3. Results

| Quantity | Coarse | Medium | Fine | IEC TR 60890 | Fine against IEC |
|---|---:|---:|---:|---:|---:|
| Cells, air + copper | 100 776 | 211 640 | 402 948 | | |
| Air rise at 0.25 h (K) | 6.99 | 6.78 | 6.87 | not given (5.3.5.2) | |
| **Air rise at 0.5 h (K)** | 10.79 | 10.52 | **10.44** | **14.41** | **−27.5 %** |
| Air rise at 0.75 h (K) | 15.78 | 15.14 | 15.23 | 16.71 | −8.8 % |
| Air rise at 0.9 h (K) | 19.26 | 18.80 | 18.67 | | |
| **Air rise at 0.975 h (K)**, top | 21.03 | 20.55 | **20.89** | **19.01** (Δt_1.0) | **+9.9 %** |
| Mean air rise (K) | 11.50 | 11.20 | 11.25 | | |
| Top / mid-height | 1.95 | 1.95 | 2.00 | 1.32 | |
| Bar mean rise (K) | 52.43 | 52.74 | 53.14 | not given by the method | |
| Bar maximum rise (K) | 54.78 | 55.18 | 55.62 | | |
| Wall and roof mean rise, outside face (K) | 5.54 / 8.29 | 5.41 / 8.43 | 5.47 / 8.46 | | |

Table 4. Values are means over the intended final window, the last 500 of 3 000 iterations; the stored runs did not record the window endpoints, so the alignment is not verified (Section 4). Air rises are plane averages, so they include the plumes over the bars. The top level is 25 mm below the roof.

![Profiles](profiles.png)

Figure 1. (a) Plane-averaged air rise against height on three grids, with the IEC TR 60890 characteristic between 0.5 h and 1.0 h. The archived image also shows a dotted line from the origin to Δt_0.5. That segment is an assumed interpolation, not the method's curve, which flattens towards zero near the floor (5.3.5.2 [2]). `reduce.py` no longer draws it, but the image cannot be redrawn until the fine grid is rerun, because its cut data were not kept. (b) Fine-grid temperature rise in the vertical plane through the bars. The colour scale stops at 30 K; the bars are at about 53 K.

### Where the heat goes (fine grid)

- **From the bars:** 71.3 W (49.1 %) by radiation, mostly to the walls, and 73.8 W by convection to the air (145.047 − 71.287 = 73.760 W, by difference). The copper side gives 145.047 W, equal to the input.
- **Through the enclosure (estimate):** walls 114.8 W, roof 30.5 W. Of this, 68 % leaves as radiation to the room and 32 % by natural convection. These come from the patch-mean wall and roof temperatures, so they are estimates (Section 4).
- **Heat balance:** not established. The patch-mean estimate of the outer loss is 145.30 W against 145.05 W input (+0.17 %), but it is not a bound (Section 4). Net radiation over all inner surfaces closes to −0.03 W.

IEC TR 60890 uses total effective power loss and assumes approximately evenly distributed losses for this comparison [2, clauses 4 and 5]. That assumption concerns where the heat originates. The calculation does not specify how much reaches the air by convection. The heat split above comes from the CFD model alone.

## 4. Verification

| Quantity | Coarse | Medium | Fine | Behaviour | U grid, fine | U iteration, fine | U numerical |
|---|---:|---:|---:|---|---:|---:|---:|
| Air rise at 0.5 h | 10.787 | 10.519 | 10.444 | monotonic; order 4.8, 2.0 used | 1.7 % | 0.3 % | **1.7 %** |
| Air rise at 0.75 h | 15.783 | 15.141 | 15.233 | oscillatory | 2.1 % | 0.2 % | 2.1 % |
| Air rise at 0.975 h | 21.032 | 20.545 | 20.888 | oscillatory | 1.2 % | 0.8 % | 1.4 % |
| Mean air rise | 11.500 | 11.200 | 11.249 | oscillatory | 1.3 % | 0.1 % | 1.3 % |
| Bar mean rise | 52.428 | 52.740 | 53.140 | diverging (R = 1.28) | not established | 0.1 % | range 1.4 % |
| Bar maximum rise | 54.782 | 55.180 | 55.616 | diverging (R = 1.09) | not established | 0.2 % | range 1.5 % |

Table 5. Grid study (ITTC 7.5-03-01-01 classification, fine-grid GCI with safety factor 1.25; `runs/common/study.py`). Refinement ratios: 1.28 (coarse to medium) and 1.24 (medium to fine) in cell count to the one-third power. The routine keeps them separate: it solves the observed order from both ratios by bisection (`runs/common/study.py`), caps it at the scheme order 2 and takes the GCI denominator from the fine ratio, r21 = 1.24 (#6169). With the mean ratio, 1.26, the earlier routine gave order 5.5 and 1.6 %. The iterative part is half the range over the last 500 iterations. U numerical is their root sum of squares.

- **The bar temperature is not grid-converged.** It rises by 0.6 % and 0.8 % between grids. Wall y+ on the bars is 4.2 on average on the fine grid, maximum 5.9. A finer near-wall grid on the bars is needed before the bar temperature is quoted with an uncertainty. On the walls y+ averages 2.1 (maximum 3.9), and on the roof 4.0 (maximum 7.1).
- **Steady solver, unsteady flow.** The SIMPLE residuals of velocity stay near 0.08. On the fine grid the monitored air levels swing by up to ±0.8 % (top level) and their drift between the last two windows of 250 iterations is below 0.2 %. The coarser grids move more: on the coarse grid the 0.75 h level swings by ±1.2 % and the 0.9 h level drifts by 1.1 % (medium grid: up to ±0.9 % and 0.6 %).
- **Radiation update.** The first runs updated the radiation every fifth iteration. The adiabatic floor then swung in temperature (its minimum fell 16 K below ambient) and the heat balance was 4.6 % short. Updating every iteration, with qr relaxed at 0.5 in the wall conditions, brought the patch-mean estimate within 1 % on all three grids. That improves the estimate; it does not close the balance (next point).
- **Radiation resolution.** Each patch is merged to about 60 coarse faces per processor for the view factors, on every grid. The radiation geometry is therefore not refined with the grid.
- **Outside coefficients.** The coefficients used and those the correlations give at the solved temperatures differ by at most 0.9 % on the three grids. At light load the roof Rayleigh number can fall below the Lloyd and Moran range. Outside that range, `reduce.py` writes `null` for `outside.h_roof_suggested` in `results.json` and records the reason in `outside.h_roof_suggested_reason`. It keeps the specified coefficients, measured temperature rises and integrated heat-balance check. A zero patch-mean loss leaves the radiative fraction undefined. Missing or nonfinite surface readings and nonpositive mean temperatures in kelvin still stop reduction. `nu_roof` and `--suggest-h` still refuse extrapolation.
- **Heat balance not established.** The reduction of these runs took the outer loss from the time-averaged patch-mean wall and roof temperatures with the boundary formula h (T − Ta) + ε σ (T⁴ − Ta⁴). That is not the integrated exterior flux: the spread of temperature over a face and in time raises the T⁴ term. Example with the coarse means: split the 2.4 m² of wall equally between 313.685 ± 3 K and hold the roof. The formula still gives 146.103 W (+0.73 %), while the integrated loss is 146.103 + 2.4 × 0.9 × σ × (6 × 313.685² × 3² + 3⁴) = 146.754 W (+1.18 %), above the 1 % limit of 146.497 W. The earlier claim of an averaging error below 0.5 % is withdrawn. `reduce.py` now takes the loss from the per-face `wallHeatFlux` integrals of walls and roof, summed at each sample and then averaged, and issues no heat-balance check without them. The v2412 source of the `wallHeatFlux` function object subtracts the field `qr` from the conducted flux when that field exists, and writes time, patch, min, max and the area integral [11]. That qr is present in these regions, its sign, and that the v2606 build behaves the same are assumed; they are to be confirmed on the rerun against the bar-side 145.05 W. The per-face histories of these runs were not kept, so the check is withheld until the grids are rerun. The patch-mean estimates stay in `results.json` and `results.md` as estimates.
- **Complete runs only.** `reduce.py` uses a run only if its manifest reports a finished solver and the expected cumulative iterations (3 000 for the grids, 1 500 for the sensitivity runs, `case.yaml`), and every monitor has all 50 samples of the common final window, iterations 2 510 to 3 000 (1 010 to 1 500 for the sensitivity runs). A run counts as complete only if its result also records that window (`window`: first 2 510, last 3 000, 50 samples) and every required monitor (five air levels, air mean, bar mean, bar maximum) has its 50 samples. All six stored manifests report a finished solver with the expected iterations, and every stored monitor has 50 samples, but these results were reduced before the window was recorded. Equal counts cannot show alignment: a series of 2 500 to 2 990 has as many samples as one of 2 510 to 3 000. Run completeness is therefore **not verified** (`runs_complete` = null), and the uncertainty check that depends on it is withheld. The computed 1.7 % and the nominal mid-height miss are kept: a shown failure stands without that evidence. The rerun will record the window. `reduce.py` also refuses to replace the published results unless the three grids, and every sensitivity case already published, are in the runs folder, and stages results.json, results.md and the figure before publication. Both fresh reduction and `--regate` back up the existing outputs and roll back earlier replacements if a later one fails. If rollback itself fails, the error names the recovery directory. The checks, and `--regate`, recompute the grid study, the mid-height miss and the heat-balance percentages from the stored means, half-ranges, cell counts and power, not from cached values. When the coarse and medium values agree but the fine value differs, no grid uncertainty is claimed (`runs/common/study.py` reports this as undefined). No grid uncertainty is claimed either unless the cell counts are positive and increase strictly from coarse to fine, and, where a run's setup records its grid name and cells, they match the folder and the manifest: copies of one mesh give no evidence of discretization error. Sample times must be the exact iterations of the window: a final row at 2 999.6 is not iteration 3 000, and such a run is rejected. After a restart from iteration s, the older run's rows after s are superseded and dropped, so a restart that stops short cannot borrow the older run's final rows; each heat-flux sample takes walls and roof from the active segment. The restart times are those of the whole case (every time-series monitor's start folders), so a monitor that wrote no file in a restart has no rows after it, and the run is rejected; a manifest that counts more restarts than the output folders show is rejected too. A non-finite reading in a required monitor makes the run incomplete, and a stored summary with a non-finite mean, half-range or drift is not complete. No grid uncertainty is claimed unless power, ambient, exterior coefficients, emissivities and the internal radiation model are recorded, and recorded identically, on all three grids: ITTC 7.5-03-01-01 (rev. 05, §3.3) holds the other parameters fixed during refinement, and an input that is not recorded does not show that. The ambient temperature in kelvin and the two exterior coefficients must be finite and positive. Emissivities must lie in [0, 1]. `make_case.py` refuses an emissivity of 0 while view-factor radiation is on, because the OpenFOAM v2606 view-factor solver divides by the patch emissivity; 0 is accepted only with `--no-radiation`. The power record must contain finite values including a positive `total_w`. All six archived runs have nonzero radiative flux from the bars. Their setup records now identify the enabled model (`viewFactor`) from those fluxes and the case configuration. Every recorded per-region cell breakdown (setup lattice counts, manifest checkMesh counts) must name exactly the air and bars regions with positive whole counts, add up to the manifest total and match the other breakdown region by region: a mesh with no copper cells cannot give the bar temperatures. The published counts do (98 400 + 2 376 = 100 776, 206 360 + 5 280 = 211 640, 392 448 + 10 500 = 402 948).

## 5. Sensitivity (coarse grid, 1 500 iterations from the coarse solution)

| Case | Power (W) | Rise at 0.5 h (K) | Rise at 0.975 h (K) | Bar mean rise (K) | Radiated share of bar heat | Against IEC, 0.5 h / 1.0 h |
|---|---:|---:|---:|---:|---:|---:|
| Base, coarse grid | 145.05 | 10.79 | 21.03 | 52.4 | 48 % | −25.2 % / +10.7 % |
| Bar emissivity 0.1 (bright copper) | 145.05 | 13.12 | 28.39 | 73.6 | 17 % | −9.0 % / +49.4 % |
| Bar emissivity 0.9 (painted) | 145.05 | 10.08 | 17.94 | 42.9 | 61 % | −30.1 % / −5.6 % |
| 1 600 A | 237.64 | 16.82 | 31.54 | 77.6 | 49 % | −21.5 % / +11.6 % |

Table 6. Sensitivity. The heat balances of these runs are also patch-mean estimates, not checks: +2.67 % (bar emissivity 0.1), +0.84 % (0.9) and +1.28 % (1 600 A); they are not part of the three-grid gate. The 1 600 A case has outside coefficients of 2.96 and 4.20 W/m²/K; the correlations give 2.98 and 4.18 at its solved temperatures. Its mid-height value was still drifting by 0.22 K over the last 500 iterations; the other cases drifted by less than 0.2 K.

- **Bar emissivity changes the answer more than anything else tested.** With bright bars the mid-height rise is within 9 % of the calculation, but the top is 49 % above it and the bars are 21 K hotter. The calculation has no input for it.
- **Power exponent.** Between 145 W and 238 W the CFD rise grows with exponent 0.90 at mid-height and 0.82 at the top (computed, coarse grid). The calculation uses 0.804.

## 6. Search for measured data

| Source | Content | Why not used |
|---|---|---|
| Szulborski et al. 2021, Energies 14(9):2427, CC BY [6] | LV switchgear, 800 × 1950 × 300 mm, 30 × 10.000 mm bars, 630 A; Maxwell, thermal and Fluent models | Measured curves at the fuse-disconnector contacts and an air probe in the upper part of the switchgear (Fig. 15), shown only as figures; the measurements took about 2 h (§5.1, after Fig. 14); the internal geometry is given only as a CAD description |
| Seker et al., simplified MV switchgear benchmark [7] | Three-phase bars of 600 mm², 830 A; thermocouples on bars, contacts and frame | Medium voltage. Table 2 gives a 750 mm frame height, 75.0 °C surface and 25.8 °C air for a Rayleigh estimate, but the measured temperatures at the probes are shown only in Fig. 7 |
| Bedkowski et al., Int. J. Thermal Sciences 111:437-449, January 2017 issue [8] | LV switchgear, 31 measured points: 24 on bars, 5 in air, 2 outside (as reported by the second reader) | Not open access; not read here |
| Barrett 2013, University of Southern Queensland thesis [9] | Tested horizontal bus zone of an LV switchboard: three 125 × 6.3 mm copper bars per phase and a neutral bar, with arrangement drawings and thermocouple locations (§3.2.1). §4.3, Tables 4.8 and 4.9: phase currents, ambient temperatures, nine busbar and two enclosure-air temperatures; mean test current 2 427 A, mean busbar 93.14 °C, mean upper air 76.65 °C | One operating point. The geometry differs: a horizontal zone of multi-bar phases at about 2.4 kA, against three single vertical bars at 1 250 A in an empty 0.6 × 0.6 × 1.0 m box. The air is measured at two points, not as plane averages at set heights, so the SW-01 mid-height and top comparisons cannot be formed. Content as reported by the second reader; the server did not answer on 1 January 2027, so not read here |
| Fjeld et al. 2017, CIRED Glasgow, paper 0345 [12] | Sealed 12 kV prototype with load-break switches, 970 × 515 × 825 mm, 350 W measured, 630 A, ambient 293 K; measured air temperature against height, upright and upside down (Fig. 4) | Medium voltage, devices inside, heat concentrated in the upper part; values only in a figure. Used in Section 7 as the measured reference for the method, not for this geometry |

Table 7. Candidates for a measured comparison. Barrett [9] gives open geometry and measured temperatures for one operating point of a different arrangement; none gives a data set for this geometry, so SW-01 stays a calculation comparison.

## 7. What the comparison is worth

**The cause of the difference remains unknown.** SW-01 misses the mid-height criterion by predicting a rise 27.5 % below the IEC calculation. Without a measurement for this geometry, the more accurate prediction is unknown. The simulations in [12] vary source position. The SW-01 sensitivity runs vary bar emissivity at fixed positions.

| Item | SW-01 CFD | IEC TR 60890 | Measured sealed enclosure [12] |
|---|---|---|---|
| Rise at mid-height (K) | 10.44 | 14.41 | about 28.7 (read from Fig. 4) |
| Calculation against that value | −27.5 % (calculation is the reference) | | 26.6 K, −7 % (−4 to −10 % with ±1 K reading) |
| Top to mid-height ratio | 2.00 | 1.32 (SW-01), 1.25 ([12], cuboid) | about 1.29 |
| Heat transfer | 49 % of bar heat radiated to enclosure surfaces | total effective power loss with approximately evenly distributed sources [2] | internal structures interfere with airflow [12] |

Table 8. The measured case. Values for [12] are read from its Figure 4 (upright, ambient 293 K): 320 K at 0.35 m and 326 K at 0.57 m give 321.7 K at mid-height, 0.4125 m (rise 28.7 K); the highest point, 0.77 m, is 330 K (rise 37 K). The calculation for [12] uses the same steps as Table 3, with the enclosure taken as a free-standing box (the step at the lower front left out): A_e = 0.500 × 1.4 + 2.450 × 0.9 = 2.905 m², k = 0.2395 ± 0.01 by the same reading of Figure 3 as Table 3, Δt_0.5 = 0.2395 × 350^0.804 = 26.6 K (25.5 to 27.7 K). The installation and partitions of [12] are not stated. For its Case C simulation, [12] models all walls except the top and back as double (steel and aluminium with a 4 mm air gap); if the test enclosure is built that way, it cools less than the method assumes, which would raise the measured value.

- **Measurement.** Fjeld et al. [12] measured a sealed 12 kV prototype (load-break switches, a circuit breaker, busbars, 350 W). The calculation lands within about 7 % of their mid-height rise and their measured profile has the slope the method assumes. In the same paper, CFD of an empty sealed cuboid (970 × 515 × 720 mm) gives a slope that depends on where the heat is (pp. 3–4). Case A, 32 evenly distributed cylinders over the height: the profile matches the method's c = 1.25 "as long as the distance to the wall is more than approximately 10 cm". Case B, 200 mm sources at 25, 50 and 75 % of the height: heat in the middle gives a slope comparable to Case A, heat in the lower part gives c "close to zero", and heat in the upper part stagnates and gives c "close to 2.0". SW-01's bars extend from 0.05 to 0.95 m, unlike the upper sources in Case B. Grouping three bars in the middle of the plan might affect the profile, but this hypothesis has not been tested. The authors discuss how internal structures disrupt airflow and how omitted cable connections may affect their simulation. They do not quantify interception of radiation by devices or cables.
- **Radiation.** Half the bar heat (49 %) reaches the walls by radiation without heating the air. Szulborski et al. [6] state the same order: at a temperature difference of several dozen degrees radiation is about 50 % of the heat from busbars. The method has no input for it. The bar emissivity of 0.5 is assumed; at 0.1 (bright copper) the mid-height miss is −9.0 % and at 0.9 −30.1 % (Table 6, coarse grid). Bar emissivity alone moves the verdict across the 25 % limit, so the comparison is only as good as that assumed value.
- **Wall heat transfer.** Outside, the walls lose 2.61 W/m²/K by convection (Churchill and Chu) and about 6 W/m²/K by radiation (ε 0.9): about 68 % of the loss leaves as radiation (Section 3). The method folds both into k and the surface factors b. The CFD wall coefficients follow the correlations within 0.9 % (Section 4). That shows the boundary is applied as intended; it does not show whether the outer or the inner side causes the difference from IEC. The mid-height air is about 5 K above the mean outer wall temperature (10.44 against 5.47 K), while radiation carries half the bar heat to the walls.
- **Heat split between bars and air.** On the fine grid, subtracting the radiated heat from the bar losses gives 145.05 − 71.29 = 73.76 W transferred to the air by convection. The IEC calculation uses the total loss and gives no convection fraction [2]. In the coarse-grid sensitivity runs, the mid-height rises were 13.12, 10.79 and 10.08 K and the corresponding top rises were 28.39, 21.03 and 17.94 K in order of increasing bar emissivity (Table 6). The top cooled more in proportion, so the ratio fell.
- **Ventilation.** None in either: the enclosure and the calculation are both closed (x = 0.804, Table 1 of the method). Real "sealed" enclosures leak at doors and glands ([12] describes its own as partially sealed); the CFD box is perfectly closed. Leakage would lower measured temperatures and is outside both.
- **One more run.** The task allowed one run if one named change explains the miss. The change that moves the mid-height verdict, bar emissivity, is already run (Table 6; at 0.1 the mid-height miss closes to −9.0 % but the top rises to +49.4 %); a further run would only pick a value, which is tuning. The more useful run, a populated enclosure, is more than one change. No run was made.

## 8. Open points

- **Figure 4 of IEC TR 60890** (factor c) was not available in any open preview. The 2022 edition also gives the curves as equations (its Tables 6 to 11). With the licensed text, c and k should be replaced and the comparison rerun with `reduce.py`, which takes a few seconds.
- **ABB Example 1 [5] is not reproduced here.** Its Table 7.11 gives 26 W (busbars) + 375.7 W (circuit-breakers) + 371.3 W (cables) = 773 W for the whole 2000 × 1600 × 700 mm assembly, and 42 °C at 1 m and 49 °C at 2 m at 25 °C ambient (17 K and 24 K rise). Table 7.12 describes the assembly as wall-mounted, separate, while the calculation row of Table 7.11 says exposed, separate. The power and cooling surface of a single section are not given, so no section calculation is made; the range of 19.5 to 21.4 K given in an earlier draft is withdrawn (it could not be reproduced from the printed values).
- **A measured case is still needed.** The Bedkowski et al. data set is the strongest LV candidate found; Barrett [9] is open but one operating point of a different layout; Fjeld et al. [12] is the only open measured sealed enclosure, and only as a figure. A version of SW-01 with devices or partitions would test whether the gap to the calculation narrows as the internal layout changes.

## 9. Reproduce

Use a Python environment with this repository's `src` on `PYTHONPATH` or with `digitalmodel` installed. The generator records `viewFactor` by default. For a diagnostic without internal radiation, pass `--no-radiation` on all three grids. This records `none`, omits the internal flux monitors and marks the radiation rows as disabled. Exterior radiation is unchanged. A missing or mixed model withholds grid uncertainty. Table 1 in `results.md` uses the recorded power for the selected current.

```sh
python make_case.py <runs>/coarse --grid coarse --start-from <runs>/coarseD --run   # coarseD: earlier coarse pass, not kept; see text
python make_case.py <runs>/medium --grid medium --start-from <runs>/coarse --run
python make_case.py <runs>/fine --grid fine --start-from <runs>/medium --run
python make_case.py <runs>/eps_bars_0p1 --grid coarse --end 1500 --eps-bars 0.1 --start-from <runs>/coarse --run
python make_case.py <runs>/eps_bars_0p9 --grid coarse --end 1500 --eps-bars 0.9 --start-from <runs>/coarse --run
python make_case.py <runs>/i1600 --grid coarse --end 1500 --current 1600 --h-wall 2.96 --h-roof 4.20 --start-from <runs>/coarse --run
python reduce.py <runs> .
```

The coarse pass sequence was: start values of h, then 2 500 iterations; h from the correlations, then 2 500 more; a 1 500-iteration pass with the radiation updated every iteration; then the final coarse run with h fixed. The last of these passes, `coarseD`, is the start solution of the final coarse run; it is not kept, so the final coarse run is reproducible only by repeating the pass sequence.

The generator writes a new or empty case directory. Run each grid in one pass for the 3 000 iterations specified in `case.yaml`. The original medium and fine runs were split into shorter jobs. The generator no longer supports in-place continuation with `--more`. The reducer still reads existing restart histories. Use a positive whole iteration count and an even, positive rank count. For `--start-from`, use the same rank count as the source case.

Both `reduce.py` and `--suggest-h` use `ambient_k` from the run's `case_setup.json` for the wall and roof temperature differences and film temperatures. Figure 1(b) subtracts the fine run's recorded ambient from the final cut. Changing `ambient_c` in `case.yaml` affects new setups. The archived grid comparison is unchanged. The ambient and surface temperatures must be finite and positive in kelvin. The reducer uses final-window surface means. `--suggest-h` requires a finished run with both readings at its final iteration.

`reduce.py` takes bar y+ only from the active segment's row at the final iteration (a superseded row of an older segment is not used, even at that iteration), and it publishes a sensitivity row only if the recorded setup has the inputs its label names and `case.yaml`'s otherwise: `i1600` needs a recorded per-bar heat and resistance that give 1 600 A and the exterior coefficients 2.96 and 4.20 W/m²/K of the command above, and `eps_bars_0p1` and `eps_bars_0p9` need a bar emissivity of 0.1 and 0.9 at 1 250 A. Every sensitivity setup must also record the coarse grid with its cells (98 400 air, 2 376 bars), the `viewFactor` internal radiation model, enclosure emissivity 0.9, ambient 308.15 K, 1 500 iterations and, except for `i1600`, the exterior coefficients 2.61 and 3.81 W/m²/K; any difference is named and nothing is published. The three archived sensitivity setups pass this check.

Runs used 4 ranks under `nice` on a shared 8-core machine (class D) while another CFD job used the other cores. Solver times were 506 s, 860 s and 2 413 s for the coarse, medium and fine grids, or 1.7, 1.4 and 2.0 µs per cell and iteration. Manifests, partition checksums and set-ups are in `results.json`. No mesh, field or log file is kept.

## References

Opened on 22 December 2026 unless marked.

1. IEC TR 60890:2014, public preview (iTeh): Table 1, Tables 3 and 4, Figure 3. https://cdn.standards.iteh.ai/samples/20257/2b51a1763d3e471eb5cfbc5c7c808285/IEC-TR-60890-2014.pdf (SHA-256 `1a331458d6dab602229d47fd65af16f6b440b1138ba0d5c81de0f53add3c1b27`)
2. IEC TR 60890:2022, public preview (iTeh): Clauses 1 to 5.4, contents list. https://cdn.standards.iteh.ai/samples/103729/ac9f2264127744829ed89c229d8fa150/IEC-TR-60890-2022.pdf (SHA-256 `f348994f49ae19935a3fe5163d41087d0714b1ee1feb31b203b43ba49f34529b`)
3. Temperature-rise verification by calculation per IEC TR 60890:2022 (blog, October 2026): exponents 0.804 and 0.715, surface factors. https://filipinoengineer.com/blog/2026/10/temperature-rise-verification-by-calculation-per-iec-tr-608902022-with-ieee-ansi-comparison.html
4. Physics Forums (2020). IEC 60890 heat rise calculations, post 1: c = 1.3185 at f = 2.8, single enclosure, all sides free. https://physicsforums.com/threads/iec-60890-heat-rise-calculations.983611
5. ABB (October 2010, back cover 1SDC007110G0201 - 10/2010). Technical Application Papers No. 11, Guidelines to the construction of a low-voltage assembly complying with the Standards IEC 61439 Part 1 and Part 2, Section 7.4, Examples 1 and 2, Tables 7.8 to 7.16 (PDF pp. 29-30). https://library.e.abb.com/public/353080ba2e0e617e48257a700024a13b/1SDC007110G0201.pdf (SHA-256 `b7b2d47016dd8bbf8a880424508aec9e882b6eae554ec54d87d227909c124153`)
6. Szulborski, M., Łapczyński, S., Kolimas, Ł. (2021). Thermal analysis of heat distribution in busbars during rated current flow in low-voltage industrial switchgear. Energies 14(9):2427. https://www.mdpi.com/1996-1073/14/9/2427 (PDF SHA-256 `ad6d32e76e6071b85962508ebf2120c6d9eb6ead7ede57d9afc0b314cf81e7af`)
7. Seker, A. E., Sakaci, E. A., Deniz, A., Celik, B., Yildirim, D. Thermal analyses for a simplified medium-voltage switchgear: numerical and experimental benchmark studies. Section 2, Table 2, Fig. 7 (opened 23 December 2026). https://magnetics.de/downloads/IEEE_Thermal%20Analyses%20for%20a%20Simplified%20MV%20Switchgear%20Numerical%20and%20Experimental%20Benchmark%20Studies.pdf
8. Bedkowski, M., Smolka, J., Bulinski, Z., Ryfa, A. (2016). Cooling enhancement in industrial low-voltage switchgear, coupled CFD and electromagnetic model compared with 31 measured points (title paraphrased). Int. J. Thermal Sciences 111:437-449, January 2017 issue. https://doi.org/10.1016/j.ijthermalsci.2016.09.025 (the publisher refused automated access on 23 December 2026; issue date and point count as reported by the second reader; not read)
9. Barrett (2013). University of Southern Queensland thesis, §3.2.1, §4.3, Tables 4.8 and 4.9. https://sear.unisq.edu.au/24629/1/Barrett_2013.pdf (not reachable on 1 January 2027; content as reported by the second reader; unconfirmed)
10. Churchill, S. W., Chu, H. H. S. (1975). Correlating equations for laminar and turbulent free convection from a vertical plate. Int. J. Heat Mass Transfer 18:1323-1329. Hot plate facing up: Lloyd, J. R., Moran, W. R. (1974). Natural convection adjacent to horizontal surface of various planforms. J. Heat Transfer 96(4):443-447, https://doi.org/10.1115/1.3450224. Ranges as in the published abstract: 0.54 Ra^1/4 for 2.2 × 10⁴ ≤ Ra < 8 × 10⁶ and 0.15 Ra^1/3 for 8 × 10⁶ ≤ Ra ≤ 1.6 × 10⁹ (upper bound from a secondary abstract summary; assumed). The abstract does not say which branch applies at exactly 8 × 10⁶ (28.72 or 30.00); `make_case.py` takes the upper one and rejects Ra outside 2.2 × 10⁴ to 1.6 × 10⁹. The roof Ra of all six runs lies between 1.93 × 10⁶ and 3.14 × 10⁶, so the coefficients used are unchanged. Full texts not opened for this run.
11. OpenFOAM v2412 source, `wallHeatFlux.C`: `wallHeatFluxBf[patchi] -= radHeatFluxBf[patchi]` when the field `qr` is found; output columns time, patch, min, max, integral. https://api.openfoam.com/2412/wallHeatFlux_8C_source.html (opened 23 December 2026)
12. Fjeld, E., Rondeel, W., Vaagsaether, K., Attar, E. (2017). Influence of heat source location on air temperatures in sealed MV switchgear. 24th International Conference on Electricity Distribution (CIRED), Glasgow, 12-15 June 2017, Paper 0345. Section Experiments, Figures 2 and 4; Case A (c = 1.25), Case B. https://library.e.abb.com/public/8e356b9a38374d619d3eda9700d35295/CIRED2017_0345_final.pdf (opened 30 December 2026; SHA-256 `be3b7f68328e4212a90bf7f23b62458139dc1dcb59c09d7e27a6b4af019df0b0`)

## Continual improvement

- Get a measured data set for a closed LV enclosure with busbars and devices (Bedkowski et al. [8] is the lead) and run SW-01 against it instead of against a calculation.
- Add a populated variant of SW-01 (devices or partitions) to test whether the stratification falls to the method's slope, as in [12].
- Replace the assumed factor c and the curve reading of k with the licensed IEC TR 60890 text, and the assumed bar emissivity with a measured value.
- Rerun the three grids with the window recorded and the per-face wall heat flux kept, so that run completeness and the heat balance can be checked.
