# HT-05: GPU cold plate, 700 W, three-grid study

**Answer. HT-05 does not pass yet. Pressure drop and heat balance meet their limits on the fine grid; grid uncertainty on the junction-to-inlet resistance does not.**

| Criterion | Limit | Result |
|---|---|---|
| Grid uncertainty on junction-to-inlet resistance | 2 % | **not met**: 3.8 % (no observed order, so 3 × the 1.28 % spread of the three grids) |
| Channel pressure drop against Shah and London with K(∞), fine grid | 5 % | met: −4.2 % (532.6 against 556.2 Pa) |
| Heat balance, fine grid | 0.5 % | met: 0.001 % |

Table 1. Programme limits (case list, HT-05) and the runs of 30 to 31 December 2026.

- **The resistance is close to the hand network.** On the fine grid it is 0.07236 K/W, 0.4 % below the network value of 0.07265 K/W.
- **The resistance limit fails on one part only.** The die and the interface layer give the same resistance to five digits on all three grids. Copper conduction scatters within 1.1 %. The wetted-wall-to-water part rises by 2.2 % and then 1.9 % with each refinement, so no order of convergence can be observed.
- **The cause is the grid across the 0.6 mm channel.** On 4, 6 and 9 cells across, the same second-order stencil over-predicts the developed Nusselt number by 6.5, 3.7 and 1.8 % (closed form, Section 3). Corrected by those amounts, the three totals agree within 0.33 %: 0.07276, 0.07252 and 0.07275 K/W. The correction is an estimate, because the closed form heats four walls and the plate heats three, through fins. It is not used for the verdict.
- **The coarse pressure drop was 17 % under Shah and London because of the grid alone.** 11.5 points come from too few cells across the channel. The developed-flow solution on the same 4 × 12 cells gives exactly that deficit. The remaining 5.4 points come from the entrance increment, of which the coarse grid resolves half. Both parts shrink as the grid is refined: −8.7 % on the medium grid and −4.2 % on the fine grid. The extrapolated value, 565.6 Pa, is 1.7 % above Shah and London.
- **Next step.** A fourth grid with about 13 cells across a channel, refined in every direction by the same ratio, should give an observable order on the resistance (Section 6).

## 1. Case

Half of a skived-copper cold plate under a 26 × 31 mm die at 700 W (350 W in the half model). There are 40 channels, each 0.6 mm wide and 3 mm high, with fins 0.400 mm thick; the plate is 50 mm long, with a 2.000 mm base and a 0.100 mm interface layer at 5 W/(m K). Water enters at 30 °C and 1.5 L/min; the channel Reynolds number is 461 (laminar). The model is solved with `chtMultiRegionSimpleFoam` (OpenFOAM v2606, build `_481094f-20260618`), steady, with constant water properties. All inputs are in [case.yaml](case.yaml), and the case is built by `scripts/cfd/heat_transfer/ht05_cold_plate.py`.

| Grid | Cells | Across a channel × up a fin | Along the flow | Solver time, 6 ranks |
|---|---:|---|---:|---:|
| Coarse | 240 180 | 4 × 12 | 100 | 0.36 h |
| Medium | 809 490 | 6 × 18 | 150 | 1.20 h |
| Fine | 2 644 065 | 9 × 27 | 225 | 3.07 h |

Table 2. Grids. Each run went 4000 iterations from a uniform start.

**Die edge (corrected).** On the earlier fine grid the die edge, 15.500 mm from the symmetry plane, fell in the middle of a cell of a 9-cell channel. The die was then 15.533 mm wide, 0.2 % too wide. The builder now puts a grid line on the edge, splitting that channel into 5 + 5 cells. The coarse and medium meshes are unchanged. The fine grid has one more column of cells, 2 644 065 instead of 2 634 840. The die resistance is now identical on all three grids.

## 2. Results

| Quantity | Coarse | Medium | Fine | Reference |
|---|---:|---:|---:|---:|
| Channel pressure drop (Pa) | 462.4 | 507.7 | 532.6 | 556.2 (Shah and London with K(∞)) |
| Against the reference | −16.9 % | −8.7 % | −4.2 % | |
| Wall friction over the channel section (Pa) | 445.2 | 483.4 | 504.1 | 496.7 (developed, no entrance) |
| Junction-to-inlet resistance, mean (K/W) | 0.07143 | 0.07176 | 0.07236 | 0.07265 (hand network) |
| Against the network | −1.7 % | −1.2 % | −0.4 % | |
| Die | 0.00716 | 0.00716 | 0.00716 | |
| Interface layer | 0.02481 | 0.02481 | 0.02481 | |
| Copper base and fins | 0.01899 | 0.01887 | 0.01908 | |
| Wetted wall to inlet water | 0.02048 | 0.02092 | 0.02131 | |
| Junction maximum to inlet (K/W) | 0.07942 | 0.08084 | 0.08201 | |
| Junction mean / maximum (°C) | 80.00 / 85.60 | 80.23 / 86.59 | 80.65 / 87.41 | |
| Heat balance | 0.0005 % | 0.0006 % | 0.0009 % | |

Table 3. Settled values: the mean of the last 500 iterations. No monitor drifted over that window (largest drift 0.0 %), and every value had settled by iteration 500. The record is [results.json](results.json), with a summary in [summary.csv](summary.csv).

| Quantity | Behaviour | Observed order | Uncertainty, fine grid |
|---|---|---:|---:|
| Junction-to-inlet resistance | steps grow (0.45 %, then 0.84 %) | none | 3.8 % (3 × spread) |
| Channel pressure drop | monotone | 1.43 | 7.7 % (GCI); extrapolated 565.6 Pa |
| Junction maximum rise | monotone | 0.42 | 9.8 % (GCI) |
| Wetted wall to inlet water | monotone | 0.21 | 26 % (GCI) |
| Copper base and fins | oscillatory | | 3.3 % (3 × spread) |

Table 4. Grid study. The routine is `htlib.gci`: GCI with factor 1.25 and the order capped at 2 for monotone data; three times the spread otherwise.

![Grid study](grid_study.png)

Figure 1. Channel pressure drop against Shah and London (left) and the resistance split against the hand network (right).

## 3. Closed form first

`scripts/cfd/heat_transfer/ht05_closed_form.py` solves the developed channel flow with the same stencil as the solver: cell-centred cells, with the wall gradient taken over half a cell. It uses each grid's cells across the channel and up the fin. Its output is [closed_form.json](closed_form.json).

| Check | Value |
|---|---|
| Shah and London f Re polynomial against the exact series, aspect ratio 0.2 | 19.0715 against 19.0705 (+0.005 %) |
| The stencil converged (24 × 120 cells) against Shah and London's Nu (H1) | within 0.2 % |
| L⁺ = L/(D_h Re) | 0.109: flow developed over most of the length |

| Grid | Developed friction on this grid | Developed Δp on this grid (Pa) | Rest of the computed Δp (Pa) | Rest over the K(∞) term (59.5 Pa) | Nu (H1) on this grid |
|---|---:|---:|---:|---:|---:|
| Coarse | −12.9 % | 432.5 | 29.9 | 0.50 | +6.5 % |
| Medium | −6.3 % | 465.3 | 42.4 | 0.71 | +3.7 % |
| Fine | −2.9 % | 482.0 | 50.6 | 0.85 | +1.8 % |

Table 5. What the grid alone does to developed laminar flow in a 0.6 × 3 mm channel.

The coarse deficit of 94 Pa (−16.9 %) splits into 64 Pa from the developed length on too few cells and 30 Pa of entrance increment not resolved. Neither part is a modelling error: both shrink with the grid, as Table 5 shows. The same stencil explains why the convective resistance rises with refinement. A coarse grid overstates the heat-transfer coefficient, as it overstates the flow for a given pressure gradient.

## 4. Verification

- **Mesh.** All four regions pass `checkMesh` on every grid: no non-orthogonality, maximum aspect ratio 3.3 (10 in the interface layer).
- **Settling.** Every monitor was flat from iteration 500 to 4000. The residual and drift records are in `results.json`.
- **Heat balance.** The water carries the 350 W of the half model to within 0.001 %.
- **Grid refinement.** The refinement is not systematic in every direction: fin cells go 2/3/4, half-fin cells 1/2/2 and die cells 3/4/6, while most directions go up by 1.5. This is a likely reason why the resistance shows no clean order. A fourth grid should refine every direction by the same ratio.

## 5. Run record

- Hierarchical partition 6 × 1 × 1, 6 ranks per run, `nice 10`, at most 16 cores in use on the host. Solver times are 0.36, 1.20 and 3.07 h (1.3 to 1.0 µs per cell-iteration). The host was shared, so these are upper bounds.
- Runs are kept outside the repository: the mesh, fields and logs are not in Git. The manifest of each run is copied into `results.json`.

```sh
python scripts/cfd/heat_transfer/ht05_cold_plate.py run --grid coarse medium fine   # needs OpenFOAM v2606
python scripts/cfd/heat_transfer/ht05_cold_plate.py reduce
python scripts/cfd/heat_transfer/ht05_closed_form.py > docs/domains/cfd/runs/ht-05-gpu-cold-plate/closed_form.json
```

## 6. Next step

Add a fourth grid with about 13 cells across a channel, refined by the same ratio in every direction, including the fins, half fins and die. That is about 8 million cells and, scaled from the fine run, about 10 h on 6 ranks. Then use the three finest grids. The closed form expects the developed Nusselt error there to fall below 1 %, which leaves room under the 2 % limit if an order appears.

## References

1. Shah, R. K., London, A. L. (1978). Laminar Flow Forced Convection in Ducts. Academic Press. Rectangular-duct f Re, K(∞) and Nu (H1) fits and the series solution.
2. Celik, I. B. et al. (2008). Procedure for estimation and reporting of uncertainty due to discretization in CFD applications. J. Fluids Eng. 130(7):078001.

## Continual improvement

- Refine every direction by one ratio in each new grid family, so that an observed order exists for every quantity.
- Run the stencil closed form before any cold-plate run, so that the expected grid deficit is known first.
