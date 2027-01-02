# HT-05: GPU cold plate, 700 W, four-grid study

**HT-05 meets all three numerical limits. A registry pass is not established.** The original setups and monitor histories are unavailable to verify matching operating conditions and settling. On the three finest grids, junction-to-inlet resistance has an observed order of 1.82 and grid uncertainty of 0.50 % against the 2 % limit. On the extra-fine grid, pressure drop is 2.08 % below the duct reference against a 5 % limit and heat imbalance is 0.0013 % against 0.5 %.

| Criterion | Limit | Before: coarse, medium, fine (30 Dec) | Now: medium, fine, extra fine (31 Dec) |
|---|---|---|---|
| Grid uncertainty on junction-to-inlet resistance | 2 % | not met: 3.8 % (no observed order, 3 × spread) | **met: 0.50 %** (GCI, observed order 1.82) |
| Channel pressure drop against duct friction plus entrance loss, finest grid | 5 % | met: −4.2 % (532.6 against 556.2 Pa) | **met: −2.1 %** (544.6 against 556.2 Pa) |
| Heat balance, finest grid | 0.5 % | met: 0.001 % | **met: 0.001 %** |

Table 1. Programme limits (case list, HT-05), unchanged, and the runs of 30 and 31 December 2026. The pass criteria and the choice of grids were fixed before the fourth run (Section 7).

- **The resistance agrees with the hand network.** On the extra-fine grid it is 0.07264 K/W, 0.01 % below the network value of 0.07265 K/W. Extrapolated to zero cell size it is 0.07294 K/W, 0.39 % above the network.
- **The pressure drop agrees with theory.** The extrapolated value, 557.9 Pa, is 0.31 % above the combined reference (556.2 Pa). On the extra-fine grid, developed friction is 1.44 % low. Keeping the full entrance term would give a total deficit of 1.29 %. The computed total is 2.08 % low.
- **Refinement trend.** The extra-fine grid refines the fine grid by 13/9 in each direction, rounded to whole cells. Each resistance step about halves: 0.84 % from medium to fine and 0.39 % from fine to extra fine. The wetted-wall-to-water part, which showed order 0.21 on the coarser three grids, now shows 1.88.
- **Scope.** These comparisons with theory do not establish accuracy against hardware (Section 6).

## 1. Case

Half of a skived-copper cold plate under a 26 × 31 mm die at 700 W (350 W in the half model). There are 40 channels, each 0.6 mm wide and 3 mm high, with fins 0.400 mm thick; the plate is 50 mm long, with a 2.000 mm base and a 0.100 mm interface layer at 5 W/(m K). Water enters at 30 °C and 1.5 L/min; the channel Reynolds number is 461 (laminar). The model is solved with `chtMultiRegionSimpleFoam` (OpenFOAM v2606, build `_481094f-20260618`), steady, with constant water properties. All inputs are in [case.yaml](case.yaml), and the case is built by `scripts/cfd/heat_transfer/ht05_cold_plate.py`.

| Grid | Cells | Across a channel × up a fin | Along the flow | Solver time, 6 ranks | In the grid study |
|---|---:|---|---:|---:|---|
| Coarse | 240 180 | 4 × 12 | 100 | 0.36 h | no |
| Medium | 809 490 | 6 × 18 | 150 | 1.20 h | yes |
| Fine | 2 644 065 | 9 × 27 | 225 | 3.07 h | yes |
| Extra fine | 8 053 500 | 13 × 39 | 325 | 8.47 h | yes |

Table 2. Grids. Each run went 4000 iterations from a uniform start.

**Which three grids, and why.** Only medium, fine and extra fine decide the verdict. Section 7 fixed this choice before the fourth run. The reducer compares the three finest available grids from `study_grids` with `DECIDING_GRIDS`. Any other combination is diagnostic. The selection has three reasons.

- The coarse grid lies outside the range where the error falls as a power of cell size. With 4 cells across a channel the stencil over-predicts the developed Nusselt number by 6.5 % and under-predicts the friction by 12.9 % (Section 3), and on coarse, medium and fine no order appears in the resistance.
- The finer pair targets the same refinement ratio in every direction (13/9), and the effective refinement ratios of the three grids are close: 1.484 and 1.450.
- The finest grid is the one the checks are made on, so the uncertainty belongs to it.

The coarse grid stays in the record and the figure. On coarse, medium and fine the result is unchanged from before: 3.8 % with no observed order.

**Die edge.** The die edge, 15.500 mm from the symmetry plane, lies on a grid line on every grid. On the fine grid it splits a channel into 5 + 5 cells, and on the extra-fine grid into 7 + 7. The die resistance is the same to five digits on all four grids.

## 2. Results

| Quantity | Coarse | Medium | Fine | Extra fine | Reference |
|---|---:|---:|---:|---:|---:|
| Channel pressure drop (Pa) | 462.4 | 507.7 | 532.6 | 544.6 | 556.2 (duct friction plus entrance loss) |
| Against the reference | −16.9 % | −8.7 % | −4.2 % | −2.1 % | |
| Wall friction over the channel section (Pa) | 445.2 | 483.4 | 504.1 | 514.2 | 496.7 (developed, no entrance) |
| Junction-to-inlet resistance, mean (K/W) | 0.07143 | 0.07176 | 0.07236 | 0.07264 | 0.07265 (hand network) |
| Against the network | −1.7 % | −1.2 % | −0.4 % | −0.01 % | |
| Die | 0.00716 | 0.00716 | 0.00716 | 0.00716 | |
| Interface layer | 0.02481 | 0.02481 | 0.02481 | 0.02481 | |
| Copper base and fins | 0.01899 | 0.01887 | 0.01908 | 0.01918 | |
| Wetted wall to inlet water | 0.02048 | 0.02092 | 0.02131 | 0.02149 | |
| Junction maximum to inlet (K/W) | 0.07942 | 0.08084 | 0.08201 | 0.08252 | |
| Junction mean / maximum (°C) | 80.00 / 85.60 | 80.23 / 86.59 | 80.65 / 87.41 | 80.85 / 87.77 | |
| Heat balance | 0.0005 % | 0.0006 % | 0.0009 % | 0.0013 % | |

Table 3. Reported means over the last 500 iterations. The largest drift reported for the original monitors (Section 4) between the last two 500-iteration means was 0.0 % (limit 0.1 %). The record is [results.json](results.json), with a summary in [summary.csv](summary.csv).

| Quantity | Coarse, medium, fine: order | Uncertainty | Medium, fine, extra fine: order | Uncertainty | Extrapolated |
|---|---:|---:|---:|---:|---:|
| Junction-to-inlet resistance | none | 3.8 % (3 × spread) | **1.82** | **0.50 %** (GCI) | 0.07294 K/W |
| Channel pressure drop | 1.43 | 7.7 % (GCI) | 1.74 | 3.0 % (GCI) | 557.9 Pa |
| Junction maximum rise | 0.42 | 9.8 % (GCI) | 2.01 | 0.70 % (GCI) | 0.08298 K/W |
| Wetted wall to inlet water | 0.21 | 26 % (GCI) | 1.88 | 1.0 % (GCI) | 0.02167 K/W |
| Copper base and fins | oscillatory | 3.3 % (3 × spread) | 1.73 | 0.73 % (GCI) | 0.01929 K/W |

Table 4. Grid study, before and now. The routine is `htlib.gci` as it stood before the run: GCI (Celik et al. 2008) with factor 1.25 and the order capped at 2 for monotone data; three times the spread otherwise. All five quantities are now monotone, with orders of 1.7 to 2.0, close to the formal order of 2.

![Grid study](grid_study.png)

Figure 1. Channel pressure drop against duct friction plus entrance loss (left) and the resistance split against the hand network (right), on all four grids.

**Against theory and the network.**

| Comparison | Extra-fine grid | Extrapolated | Reference |
|---|---:|---:|---:|
| Pressure drop against duct friction plus entrance loss | −2.1 % | +0.31 % | 556.2 Pa |
| Resistance against the hand network | −0.01 % | +0.39 % | 0.07265 K/W |
| Wetted-wall part, corrected by the closed form, against its extrapolated value | +0.06 % | | 0.02167 K/W |

Table 5. The extrapolated values lie within 0.4 % of both references. The last row is an independent check: scaling the extra-fine wetted-wall part by the stencil's Nusselt error (+0.90 %, Section 3) gives 0.02169 K/W, 0.06 % above the Richardson estimate of 0.02167 K/W.

## 3. Closed form first

The pressure reference adds Shah and London’s fully developed friction (Eq. 341) to the entrance loss from Steinke and Kandlikar’s K(∞) fit (reference 3). The field `expected_error_with_entrance_pct` compares the predicted pressure drop with that sum. The independent friction series follows from Eqs. 333 and 340. The entrance term assumes the asymptotic loss applies at this length.

`scripts/cfd/heat_transfer/ht05_closed_form.py` solves the developed channel flow with the same stencil as the solver: cell-centred cells, with the wall gradient taken over half a cell. It uses each grid's cells across the channel and up the fin. Its output is [closed_form.json](closed_form.json).

| Check | Value |
|---|---|
| Shah and London f Re polynomial against the exact series, aspect ratio 0.2 | 19.0715 against 19.0705 (+0.005 %) |
| The stencil converged (24 × 120 cells) against Shah and London's Nu (H1) | within 0.2 % |
| L⁺ = L/(D_h Re) | 0.10854 for the full channel |
| Hydrodynamic entrance length | 36.85 mm of 50 mm, leaving 13.15 mm (26.3 %) fully developed |

At aspect ratio 0.2, Shah and London’s [Table 41](https://www.sciencedirect.com/topics/engineering/fully-developed-velocity-profile) gives L⁺ = 0.08 for the centreline velocity to reach 99 % of its fully developed value. With Re = 460.648 and D_h = 1 mm, the entrance length is 0.08 × 460.648 × 1 mm = 36.85 mm. Most of the channel is developing. The developed-flow stencil is a reference for separating friction from the estimated entrance contribution.

| Grid | Developed friction on this grid | Developed Δp on this grid (Pa) | Rest of the computed Δp (Pa) | Rest over the K(∞) term (59.5 Pa) | Nu (H1) on this grid |
|---|---:|---:|---:|---:|---:|
| Coarse | −12.9 % | 432.5 | 29.9 | 0.50 | +6.5 % |
| Medium | −6.3 % | 465.3 | 42.4 | 0.71 | +3.7 % |
| Fine | −2.9 % | 482.0 | 50.6 | 0.85 | +1.8 % |
| Extra fine | −1.4 % | 489.5 | 55.1 | 0.93 | +0.90 % |

Table 6. What the grid alone does to developed laminar flow in a 0.6 × 3 mm channel.

The closed form predicted the extra-fine developed errors before the run (−1.44 % friction, +0.90 % Nusselt number; Section 7). The computed pressure drop is 544.6 Pa: 489.5 Pa of developed flow on this grid and a remainder of 55.1 Pa attributed to entrance effects, 93 % of the K(∞) term. Both parts approach theory as the grid is refined. Corrected by each grid's Nusselt error, the four totals agree within 0.43 %: 0.07276, 0.07252, 0.07275 and 0.07284 K/W. The correction is an estimate, because the closed form heats four walls and the plate heats three, through fins. It is not used for the verdict.

## 4. Verification

- **Mesh.** All four regions pass `checkMesh` on every grid with zero non-orthogonality. Outside the interface layer the maximum aspect ratio is 3.70372 in fine-grid water, die and copper. The split channel gives (50/225 mm)/(0.300/5 mm) ≈ 3.70370. The interface layer reaches 10.
- **Settling.** The original reducer reported zero maximum drift across inlet and outlet pressure, temperatures, outlet mass flow and drag. It stored final wall heat means and the pressure drop without checking drift in either. The original case setups and monitor histories were unavailable for review. The summaries cannot establish matching operating conditions, complete windows or settling on every wall and on the pressure difference.
- **Registry evidence.** The [registry](../../benchmark-registry.yaml) classifies partial evidence as `not run`. The four runs took place. Their manifests list 4000 iterations each and the mesh results cover all four regions. The three true flags in `checks_on_fine_grid` describe the numerical comparisons in Table 8. The original record has no `study_status`. Establishing a pass requires the case setups and monitor histories for a new reduction under Section 8.
- **Heat balance.** The water carries the 350 W of the half model to within 0.0013 %.
- **Grid refinement.** Fine to extra fine targets 13/9 before rounding (Table 7). From medium to fine, fin cells go 3 to 4 and half-fin cells 2 to 2, while most directions go up by 1.5. The three finest grids show orders of 1.7 to 2.0. The reason for the missing resistance order on the coarser grids is not established.
- **Reproduction.** The stored resistance uncertainty is 0.501929 %. Applying `htlib.gci` to the rounded per-grid values gives 0.50154 %. Both round to 0.50 %, as checked in `tests/cfd/test_ht05_cold_plate.py`.

## 5. Run record

- Hierarchical partition 6 × 1 × 1, 6 ranks per run, `nice 10`. Solver times are 0.36, 1.20, 3.07 and 8.47 h (1.33 to 0.95 µs per cell-iteration). The extra-fine run took 8.47 h against the 9.4 to 11.9 h estimated before it. The host was shared, so these are upper bounds.
- Runs are kept outside the repository: the mesh, fields and logs are not in Git. The manifest of each run is copied into `results.json`.
- **Use a new `--root` to keep earlier cases.** Both `mesh` and `run` rebuild the selected case directories from scratch. Only `run` launches the solver. It records the time for that fresh run. The driver has no standalone `solve` action or restart mode. The example stops if the run directory already exists.

```sh
root="$HOME/ht05-study"
mkdir "$root" &&
    python scripts/cfd/heat_transfer/ht05_cold_plate.py run --root "$root" --grid coarse medium fine extra_fine &&
    python scripts/cfd/heat_transfer/ht05_cold_plate.py reduce --root "$root" --out "$root/report"
```

To reproduce the closed-form comparison against the committed four-grid record, run `python scripts/cfd/heat_transfer/ht05_closed_form.py` from the repository root.

## 6. Limits

- **Hardware accuracy remains unestablished.** HT-05 compares the method with a resistance network and the combined duct reference. On the [HT-03 fine grid, Tables 3 and 5](../ht-03-micro-channel/README.md#2-temperatures), the method overpredicted thermocouple temperature rise above the water inlet by 1 to 14 % and total pressure drop by 23 to 29 %. Those errors apply to HT-03 alone.
- **Constant water properties.** Viscosity and conductivity do not vary with temperature, so the resistance does not depend on heat flux here.
- **Pressure-drop uncertainty.** The grid uncertainty on pressure drop is 3.0 %. It is not a programme criterion, but it means the extra-fine value is known to about ±3 %; the extrapolated value carries the comparison with theory.
- **Half model and symmetry.** The plate is modelled in half, with the die centred; a die off centre needs the full model.
- **Single operating point.** One flow (1.5 L/min) and one power (700 W). Other points need their own runs or HT-06's porous model.

## 7. Fourth grid setup and pre-run criteria, 31 December 2026

Commit `e581db5494` recorded the grid choice, numerical limits and settling rule before the extra-fine run. Table 8 gives those limits. Section 2 reports the results and Section 4 describes what the original reducer checked.

### Set-up

**Grid.** `extra_fine` in [case.yaml](case.yaml): every count of the fine grid times 13/9, to the nearest whole cell.

| Direction | Fine | Extra fine | Ratio |
|---|---:|---:|---:|
| Along the flow | 225 | 325 | 1.444 |
| Across a channel | 9 | 13 | 1.444 |
| Up a fin | 27 | 39 | 1.444 |
| Base | 14 | 20 | 1.429 |
| Across a fin / half fin | 4 / 2 | 6 / 3 | 1.5 / 1.5 |
| Up the die / interface layer | 6 / 4 | 9 / 6 | 1.5 / 1.5 |

Table 7. Cells in each direction. Small counts cannot take 13/9 exactly; the nearest whole cell differs from it by 4 % at most.

**Hand checks.**

- **Cells.** 381 across the half plate (3 + 20 × 13 + 19 × 6 + 3, plus 1 where the die edge splits a channel into 7 + 7) and 59 up the base and fins, over 325 along the flow, give 7 305 675. The die and interface layer add 169 × 295 × 15 = 747 825. Total **8 053 500**, 3.05 times the fine grid; the effective refinement ratio is (8 053 500 / 2 644 065)^(1/3) ≈ 1.450.
- **Die edge.** 15.500 mm lies on a grid line: channel 16 (15.2 to 15.8 mm) is split at 15.5 mm into 7 + 7 cells. Along the flow the die edges fall on grid lines too: the die covers cells 79 to 247 of 325 (12 mm = 78 × 50/325 mm).
- **Wall distance.** The first cell centre is 0.023 mm from a fin wall (0.6/13/2) and 0.038 mm from the base and lid (3/39/2), 1/26 of the channel width. The flow is laminar (Re 461), so no wall function applies; for scale, the developed wall shear of 2.5 Pa gives y⁺ = 1.5 at the first centre.
- **Closed form on this grid** (Section 3, [closed_form.json](closed_form.json)): developed friction −1.44 % and developed Nusselt number (H1) +0.90 %, each half the fine-grid value, as second order expects ((9/13)² = 0.48). With the full entrance term the expected total pressure-drop error is −1.3 %.
- **Memory.** Estimated at about 1.5 kB per cell for the solver, 12 GB over 6 ranks, and up to about 9 GB for the serial meshing steps on the 9.2 million cells of the block before the void is cut out. About 25 GB was free when the run was set up.
- **Run time.** At 1.05 to 1.33 µs per cell-iteration on 6 ranks (fine and medium runs), 4000 iterations take 9.4 to 11.9 h.
- **Mesh.** `checkMesh` must report `Mesh OK` on all four regions; the builder stops otherwise.

### What the result must show to pass

The limits are those of the programme, unchanged. The study uses the three finest grids (medium, fine and extra fine) and `htlib.gci` as it stands; the checks are made on the extra-fine grid.

| Criterion | Limit | Numerical check |
|---|---|---|
| Grid uncertainty on junction-to-inlet resistance | 2 % | `grid_study.r_junction_to_inlet.uncertainty_pct` ≤ 2.0. With an observed monotone order this is the GCI (factor 1.25, order capped at 2). Without one it is 3 × the spread of the three values, which is at least about 3 × 0.84 % = 2.5 % (the medium-to-fine step alone), so the case then fails. |
| Channel pressure drop against duct friction plus entrance loss | 5 % | \|`pressure_drop_error_pct`\| ≤ 5.0 on the extra-fine grid |
| Heat balance | 0.5 % | `heat_balance_pct` ≤ 0.5 on the extra-fine grid |

Table 8. Numerical criteria recorded before the fourth run. The original settling requirement follows verbatim.

> The run is valid only if it completes its 4000 iterations, all four regions pass `checkMesh`, and the settled values (mean of the last 500 iterations) drift by less than 0.1 % from the 500 before; otherwise it is reported as not settled, not as passed. No setting is changed to make the case pass. If a criterion fails, HT-05 is reported as failed, with the numbers.

## 8. Reducer checks added after the run, 1 January 2027 (UTC)

The original four-grid record (`0fc3c3b320`, 31 December 2026) predates these checks. They apply to new reductions. The changes covered window completeness and study status (`b0978baaeb`), grid identity and pressure-drop drift (`bac5ec15ec`), then operating conditions and individual wall heat histories (`a4771e9630`).

Every case must record its own grid name and cell counts in `case_setup.json`. Its solver, heater power, flow, inlet temperature, geometry, water properties and solid properties must match [case.yaml](case.yaml) before reduction. Counts for other grids and reporting settings may differ. Each manifest must match the hand count for its grid (240 180, 809 490, 2 644 065 or 8 053 500 cells).

Each deciding grid must complete 4000 iterations and pass `checkMesh` in all four regions. Pressure, temperature, mass flow, drag and wall heat flow each need a finite sample every 10 iterations in the final two 500-iteration windows. The reducer checks the heater (`bottom` on the die) and both sides of the die–interface, interface–copper and copper–water contacts. It tracks the heat integral and drag separately on `water_to_copper`. Every monitor and the pressure drop (inlet mean minus outlet mean in each window) must drift by less than 0.1 % relative to the final mean.

The current reducer sets `study_status` to `valid` only for the declared triplet with all settling checks satisfied. Only then can the reducer set the numerical flags for Table 8 to true. A complete pair of windows ending early, a short run, a failed mesh check or excessive drift gives `not settled`. A different set of grids gives `diagnostic`. Neither status can pass. With fewer than three grids the reducer omits the grid study and verdict flags. With no manifests, a mismatched setup or cell count, a missing heat patch, gaps in the windows, malformed monitor data or invalid plot values, reduction stops before replacing the reports.

## References

1. Shah, R. K., London, A. L. (1978). Laminar Flow Forced Convection in Ducts. Academic Press. The [rectangular-duct equations](https://www.sciencedirect.com/topics/engineering/fully-developed-flow) give the series (333 and 340) and polynomial (341). The [H1 fit](https://www.sciencedirect.com/topics/engineering/fully-developed-velocity-profile) is Eq. 349.
2. Celik, I. B. et al. (2008). Procedure for estimation and reporting of uncertainty due to discretization in CFD applications. J. Fluids Eng. 130(7):078001.
3. [Entrance loss in rectangular channels, Eq. 3.18](https://www.sciencedirect.com/topics/engineering/fully-developed-region). The publisher credits Steinke and Kandlikar (2005) for the K(∞) polynomial. The original paper was not checked directly.

## Continual improvement

- Keep refinement ratios close across directions and check the observed order for each quantity.
- Run the stencil closed form before any cold-plate run, so that the expected grid deficit is known first and the cells across a channel are chosen from it (about 13 across for a 1 to 2 % developed friction error in this channel).
- Retain the case setups and both monitor windows with each study so the settling checks can be repeated.
- Compare the resolved method with a measured cold-plate curve when one is available; theory agreement does not establish accuracy against hardware.
