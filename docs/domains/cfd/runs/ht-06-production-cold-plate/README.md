# HT-06: production-pitch cold plate with manifold, resolved and porous

**Answer.** The porous fin block reproduces the resolved model's thermal resistance within 0.72 % at 1.0, 1.5 and 2.0 L/min (limit 5 %): pass. Its pressure drop is 2.2 to 4.2 % above the resolved fine grid, but the resolved pressure drop itself carries a grid uncertainty of 9 to 18 %. Against the extrapolated resolved value the porous model is 2.5 to 10.6 % low, so the pressure-drop criterion is **not established**. `results.json` records this as `"pass": {"r_heater_mean_k_w": true, "dp_ports_pa": null}`: a flow passes when |difference| plus the resolved grid uncertainty is within 5 %, fails when |difference| minus it exceeds 5 %, and anything else, or a flow not compared, is not established (`reduce.judge`). The busiest channel takes 7 to 11 % more than the mean channel flow in the resolved model and 4 to 7 % more in the porous model.

| Flow (L/min) | Resistance, resolved / porous (K/kW) | Difference | Pressure drop, resolved / porous (Pa) | Difference | Resolved Δp grid uncertainty |
|---:|---:|---:|---:|---:|---:|
| 1.0 | 28.24 / 28.04 | -0.7 % | 1080 / 1124 | +4.2 % | 8.6 % |
| 1.5 | 25.19 / 25.06 | -0.5 % | 1708 / 1757 | +2.9 % | 15.5 % |
| 2.0 | 23.55 / 23.48 | -0.3 % | 2387 / 2440 | +2.2 % | 18.0 % |

Table 1. Fine grids, whole plate at 1000 W. Resistance is the mean heater temperature minus the inlet temperature, per watt. Details in [results.md](results.md).

This comparison of two models leaves the resolved reference unverified. The programme requires both HT-03 and HT-05 to pass. HT-03 misses its measurement limits. HT-05 meets its numerical limits, but matching operating conditions and settling remain unverified. No measured curve for this design was available for the comparison.

**What the resolved reference is worth (31 Dec 2026, after the HT-05 and HT-03 work).**

| Quantity | Worth | Evidence |
|---|---|---|
| Resistance, resolved | Grid change at most 0.07 % (Section 2). Accuracy against hardware remains unestablished. | HT-05 met its 2 % limit with 0.50 % uncertainty on the three finest grids. Convection dominates the refinement change, but copper contributes 0.0002101 of 0.0006054 K/W (34.7 %) from medium to fine and 36.0 % from fine to extra fine. Copper uncertainty was 3.30 % by the spread rule on the coarser three grids and 0.73 % by GCI on the finer three ([HT-05, Tables 3–4](../ht-05-gpu-cold-plate/README.md)). |
| Resistance, porous against resolved | Holds: within 0.72 % | A model-to-model comparison, unaffected by the points above |
| Pressure drop, resolved fin block | The fine-grid stencil underpredicts fully developed channel friction by 4.4 %. Applying this deficit to the whole fin block is an estimate. | For the 0.300 × 3.000 mm channel, `ht05_closed_form.fv_ratio` gives developed friction errors of −13.7 %, −7.2 % and −4.4 % on 4 × 10, 6 × 15 and 8 × 20 cells. It excludes developing flow and entry and exit losses. On HT-05’s fine grid the developed friction error was −2.95 % and the total pressure-drop error was −4.24 %. |
| Pressure drop, against hardware | Not established | HT-03 reads 23 to 29 % above measurement. One change at a time, only a channel width some 5 % above the drawing, with a sharp-edged inlet loss, brings it within 10 %; that is not documented in the source |

Table 1a. The resolved reference, quantity by quantity.

The pressure-drop criterion stays **not established**. The resolved values should be repeated on grids with about 8, 12 and 16 cells across a channel before the porous model is judged on pressure drop. That is the first condition of the [lookup-table proposal](../../cold-plate-lookup-proposal.md).

## 1. Case

A skived-copper cold plate at the fin pitch now used for 1 kW accelerators, with an inlet and an outlet manifold. The dimensions are assumed round values of the published kind; no vendor drawing is used. Inputs are in [case.yaml](case.yaml); the case is built and run by [make_case.py](make_case.py) and reduced by [reduce.py](reduce.py).

| Item | Value |
|---|---|
| Fin block | 40 mm along the flow × 39.7 mm wide; 79 channels |
| Channel width; fin thickness; pitch | 0.300 mm; 0.200 mm; 0.500 mm |
| Fin height; base thickness | 3.000 mm; 2.000 mm |
| Manifolds | 6 mm along the flow, 6 mm deep (3 mm above the fin tips), across the full width |
| Ports | 12.3 × 6 mm, on the plate centre line, inlet and outlet on opposite ends (straight-through) |
| Heater (die footprint) | 26.0 × 31.3 mm, centred under the fin block, 1000 W (123 W/cm²), uniform flux |
| Coolant | water, 30 °C inlet, constant properties as HT-05; 1.0, 1.5 and 2.0 L/min |
| Solid | copper, 390 W/(m K) |
| Channel Reynolds number | 170, 254 and 339: laminar; port Reynolds number about 2400 to 4800 |
| Solver | `chtMultiRegionSimpleFoam`, OpenFOAM v2606 (build `_481094f-20260618`), laminar, steady, gravity off |
| Domain | half plate, symmetry plane along the flow through the central channel |

Table 2. Set-up.

**Resolved model.** Water and copper on one block lattice; every channel and fin is meshed (4/6/8 cells across a channel, 2/3/4 through a fin).

**Porous model.** The fin block is two overlapping regions of the same box:

- **Water** with a Darcy-Forchheimer resistance. Along the flow, d = 2 fRe/(ε D_h²) from the Shah and London laminar friction for a 0.1 aspect-ratio duct (fRe = 21.18), and f = K(∞)/(ε² L) for the developing-flow excess (K(∞) = 0.826); ε = 0.6. Vertically, d = 12/(ε s²) for flow between plates. Across the fins, 10 times the axial value (Section 3).
- **Fins**, a solid with κ = (1 − ε) κ_Cu = 156 W/(m K) along and up the fins and 1.03 W/(m K) across them.
- The two exchange heat through `constantHeatTransfer`: h = 8.2 to 8.6 kW/(m² K) from the Stephan correlation for simultaneously developing flow between plates (mean Nusselt number 7.9 to 8.3), times the wetted area per volume, 4200 m⁻¹ (fin sides and channel floor).
- The fin roots meet the copper base over the whole block area; the channel floor is lumped into the volumetric exchange.

All coefficients come from duct theory; none is fitted to the resolved runs.

## 2. Verification

- **Grids.** Three grids per model. The resolved grids are refined by exactly 1.5 and 4/3. The porous grids use the same ratios along the flow and vertically, but across the plate they round to 20, 29 and 39 cells (ratios 1.45 and 1.34), so the porous GCIs in `results.json` are indicative only; the text quotes the porous half-ranges and the verdict uses only the resolved GCIs. Resolved: 0.28, 0.94 and 2.22 million cells; porous: 0.04, 0.12 and 0.29 million. The original run reported 45 `checkMesh` passes. Independent confirmation is **not established** because the mesh logs were not retained.
- **Resistance.** Grid-converged: it changes by 0.07 % or less from the medium to the fine grid at every flow. The porous values have a half-range of 0.08 % or less across grids.
- **Pressure drop.** Not grid-converged in the resolved model. The value rises by 3 to 7 % per refinement, with observed orders 0.7 to 1.2. GCI on the fine grid: 8.6, 15.5 and 18.0 % at 1.0, 1.5 and 2.0 L/min. The cause is not established; the developing flow at the channel entries and the manifold jets are the candidates. A fourth grid (about 5 million cells) is the next step.
- **Settling.** Over the last 200 iterations the resistance moved by 0.09 % or less. The resolved fine-grid pressure drop moved by 0.3 to 1.6 %. The cause is **not established** without the transient fields.
- **Heat balance.** In the resolved runs the water takes 500.0 W of the 500 W (half plate) through the wetted walls. The porous outlet carries the power within +0.6 %. The resolved fine-grid outlet temperature is biased (+0.6 to +4.2 %) by water flowing back in through part of the outlet port. It is not used.
- **Theory.** The resolved fin-block pressure drop on the fine grid is -0.4, +1.4 and +3.3 % from the combined channel reference (friction plus entrance loss).

**Independent check.** Recomputing the 24 three-grid studies from the 18 run summaries gives maximum |difference| + GCI of 0.7154 % (rounded up) for resistance, leaving 4.28 percentage points against 5 %. The pressure intervals all cross 5 %. The unequal-ratio order and GCI equations agree with [pyGCS 1.1.1](https://pypi.org/project/pyGCS/1.1.1/). The rectangular-duct series solution gives fRe = 21.169, within 0.04 % of the fit. The Darcy and inertial terms agree with [OpenFOAM Foundation 12](https://github.com/OpenFOAM/OpenFOAM-12/tree/master/src/finiteVolume/cfdTools/general/porosityModel/DarcyForchheimer). The K(∞) coefficients match the published fit in reference 4. Applying that asymptote to this finite channel and using the Stephan coefficients remain assumptions. The v2606 implementation was not checked directly.

## 3. Lessons

These observations come from the original runs. Independent confirmation of the trial settings, swings and solver behaviour is **not established** because the fields and logs were not retained.

- **Anisotropic solids at a coupled wall.** `constAnIso` hands |κ| to `turbulentTemperatureRadCoupledMixed` with `kappaMethod solidThermo`: 220.6 W/(m K) here, against 156 for the fin roots. The region then gives off only 71 % (156/220.6) of the heat the wall passes into it, and the heat balance fails by 29 %. Use `kappaMethod function` with `kappaValue` set to the normal conductivity.
- **Anisotropic porosity in OpenFOAM's `DarcyForchheimer`.** It treats the trace of the resistance tensor implicitly and the rest explicitly. A cross-fin resistance 10⁴ times the axial one left the pressure swinging by 16 to 74 % at the end of the runs. With 10 times, the swing is below 1.2 %. That first set gave the same resistance to 0.2 %, but its flow split was almost uniform: max/min 1.004/0.987 of the mean at 1.5 L/min.
- **`constantHeatTransfer` between overlapping regions** is stiff at h·a = 3.5 × 10⁷ W/(m³ K). Explicit coupling diverged within 20 iterations; `semiImplicit yes` converges.
- **Flux-weighted outlet averages** need a check for backflow at the port before they count as a heat balance.

## 4. Reproduce

```sh
alias py='uv run --no-project --python 3.12 --with numpy --with scipy --with matplotlib --with pyyaml python'
py make_case.py <runs>/res_coarse_q1.5 --model resolved --grid coarse --flow 1.5 --run
py make_case.py <runs>/res_medium_q1.5 --model resolved --grid medium --flow 1.5 --start-from <runs>/res_coarse_q1.5 --end 800 --run
py make_case.py <runs>/res_medium_q1.5 --resume          # until the manifest says finished
py make_case.py <runs>/por_fine_q1.5 --model porous --grid fine --flow 1.5 --run
py reduce.py <runs>
py reduce.py --rejudge   # recompute the verdict of the committed results.json; no runs needed
```

- **Inputs the reduction accepts.** Each flow needs a unique fine-grid comparison and three positive, finite resolved grid values. NumPy integer flows match 1.0 and 2.0. Missing or invalid data, a negative uncertainty or an inconsistent comparison leaves the affected flow **not established** (`null`). The 5 % comparison allows 10⁻¹³ percentage points for floating-point rounding. Monitor averages need 20 finite samples over the last 200 iterations.

- **Runs.** Each call solves for at most `--budget` seconds (default 540), writes and stops; `--resume` continues the case from its last write. All runs used 4 ranks (hierarchical 2 × 2 partition, checksum in `results.json`) under `nice 19`, on a host shared with another CFD job.
- **Run lengths.** Resolved: coarse grids ran 1000 to 1500 iterations; medium grids 600 to 800 and fine grids 500 to 600, each started from the next coarser grid or from another flow. Porous: every run went 1500 iterations from a uniform start.
- **Solver time.** 1.7 h for the nine resolved runs and 0.25 h for the nine porous runs. Speed was 0.6 to 1.2 µs per cell-iteration (resolved) and 0.45 (porous fine).
- **Not kept.** Mesh, fields and logs are not kept.

## References

1. Shah, R. K. and London, A. L. (1978). Laminar Flow Forced Convection in Ducts. Academic Press. [Rectangular-duct friction polynomial, Eq. 341](https://www.sciencedirect.com/topics/engineering/fully-developed-flow).
2. Stephan, K. (1959). Wärmeübergang und Druckabfall bei nicht ausgebildeter Laminarströmung in Rohren und in ebenen Spalten. Chemie Ingenieur Technik 31(12):773-778. Mean Nusselt number between parallel plates, simultaneously developing flow.
3. Celik, I. B. et al. (2008). Procedure for estimation and reporting of uncertainty due to discretization in CFD applications. J. Fluids Eng. 130(7):078001.
4. [Entrance-loss fit, Eq. 3.18](https://www.sciencedirect.com/topics/engineering/fully-developed-region), credited to Steinke and Kandlikar (2005).

## Continual improvement

- Judge porous pressure drop only against resolved grids whose developed friction deficit is below 2 % by the stencil closed form (2.12 % at 12 × 30 and 1.24 % at 16 × 40).
- Seek a published flow-resistance curve for a skived cold plate; until then, every HT-06 number is model against model.
