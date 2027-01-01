# HT-03: copper micro-channel heat sink, conjugate heat transfer

**Answer. The run is numerically sound but does not meet the programme's limits against the measurements.**

| Criterion | Limit | Result |
|---|---|---|
| Thermocouple temperature rise against measurement, three flows | 5 % | **not met**: up to 6.1 % high at Re 226, 13.2 % at Re 890 and 13.6 % at Re 1454 |
| Pressure drop against measurement, three flows | 10 % | **not met**: 23 to 29 % high |
| Grid uncertainty, three grids at each flow | 3 % | met: 0.5 to 0.7 % on channel pressure drop, about 0.1 % or less on temperature |

- **The solver is not the cause.** An unheated run gives the laminar friction of duct theory (Section 4). Heat balances to within 0.6 %.
- **The paper's own model misses the same limits.** The predicted thermocouple rises in this study are within 4.4 % of the paper's predictions. Both models overpredict the measured rises. The 5 % limit is tighter than the source achieved.
- **Pressure drop is the open question.** The computed channel alone, with no inlet or outlet loss, already reaches the measured total at Re 890. See Section 3.
- **One change at a time (Section 3.1, 31 Dec 2026).** At each of three flows, one coarse-grid baseline was compared with three runs that each changed one input. No single item explains either miss. Widening the channel from 231 to 243 µm was the only tested set-up change that reduced total pressure-drop error by more than 10 percentage points at all three flows. With both loss coefficients at 1, the reductions were 13.76, 13.43 and 12.49 points at Re 226, 890 and 1454 respectively. Channel pressure drop fell by 11 to 12 %. Together with a sharp-edged inlet loss, all three flows come within 10 % (5.5, 9.1 and 5.3 %). Neither the 5 % width nor the sharp-edged coefficient is documented in the paper, so this is not established. The T2 temperature-rise error stays above +12 % at Re 890 and 1454. Widening the channel increases it by about 2 percentage points.
- **Use.** On the fine grid, predicted thermocouple temperature rises above the water inlet are 1 to 14 % high (Table 3). No correction is recommended until the pressure gap is explained, because both depend on the true channel size and flow.

## 1. Case

Twenty-one rectangular channels, 231 µm wide, 713 µm deep and 44.764 mm long, in a copper block under a polycarbonate cover, cooled by water and heated at 100 W/cm² from below [1]. One half of one channel and its wall is solved with `chtMultiRegionSimpleFoam` (OpenFOAM v2606): water, copper and cover together, laminar flow.

| Item | Value | Source |
|---|---|---|
| Heater power | 448 W over 21 channels | paper, Eqs. 1 and 14 |
| Inlet temperature at Re 226 / 890 / 1454 | 17.0 / 16.4 / 14.6 °C | difference between Figs. 7a and 6a; the text says 15 °C |
| Water viscosity and conductivity | vary with temperature; viscosity fit within 0.1 % of its formula | paper varies viscosity only |
| Copper, cover conductivity | 401, 0.2 W/m/K | paper |
| Slots in the copper | three, 1.6 mm wide, 3.175 mm high, adiabatic | height scaled from Fig. 2b |
| Thermocouple plane | 3.175 mm below the top surface | paper, Table 1 |

Table 1. Set-up. Measured values were read from scans of Figs. 4 and 6a, good to about 0.3 K and 0.005 bar.

| Grid | Cells | Cells across half channel × depth |
|---|---:|---|
| Coarse | 228 348 | 12 × 40 |
| Medium | 634 400 | 17 × 57 |
| Fine | 1 826 784 | 24 × 80 |

Table 2. Grids, refined by √2 in every direction. All three were run at each flow.

## 2. Temperatures

| Re | Grid | Source | T1 | T2 | T3 | T4 |
|---:|---|---|---:|---:|---:|---:|
| 226 | | measured | 39.8 | 49.1 | 61.4 | 70.2 |
| 226 | | paper's prediction | 40.0 | 52.0 | 63.3 | 73.0 |
| 226 | fine | this work | 40.3 | 52.1 | 63.3 | 73.2 |
| 226 | | this work against measured | +1.2 % | +6.1 % | +3.1 % | +4.3 % |
| 226 | | this work against paper's prediction | +0.7 % | +0.2 % | +0.0 % | +0.3 % |
| 890 | | measured | 24.0 | 28.7 | 33.9 | 39.2 |
| 890 | | paper's prediction | 25.0 | 32.4 | 37.8 | 42.6 |
| 890 | fine | this work | 25.7 | 32.5 | 37.8 | 42.4 |
| 890 | | this work against measured | +7.1 % | +13.2 % | +11.4 % | +8.1 % |
| 890 | | this work against paper's prediction | +2.8 % | +0.3 % | -0.1 % | -0.5 % |
| 1454 | | measured | 20.8 | 24.6 | 28.9 | 32.9 |
| 1454 | | paper's prediction | 22.1 | 28.5 | 33.5 | 37.7 |
| 1454 | fine | this work | 22.2 | 27.9 | 32.2 | 36.0 |
| 1454 | | this work against measured | +6.6 % | +13.6 % | +11.5 % | +9.6 % |
| 1454 | | this work against paper's prediction | +0.3 % | -1.9 % | -3.8 % | -4.4 % |

Table 3. Temperature rise above the water inlet (K) at the four thermocouples, finest grid. Each rise is the thermocouple temperature minus the inlet temperature. The error against measurement is the difference between predicted and measured rises divided by the measured rise, expressed as a percentage. The calculation uses the [unrounded values](results/results.json).

![Comparison](results/comparison.png)

Figure 1. Temperature along the thermocouple plane, and pressure drop. The dips are at the slots, as in the paper.

The middle thermocouples (T2, T3) show the largest gap at every flow, in the paper's prediction as well.

**Heat path.** The water takes about 99 % of its heat from the side wall and floor and under 1 % through the cover, so treating the cover as adiabatic would change the heat balance by less than 1 %.

| Re | Heat into the half cell (W) | To water through side wall and floor | Through cover | Balance |
|---:|---:|---:|---:|---:|
| 226 | 10.667 | 99.2 % | 0.8 % | +0.30 % |
| 890 | 10.667 | 99.2 % | 0.8 % | +0.35 % |
| 1454 | 10.667 | 99.3 % | 0.7 % | +0.51 % |

Table 4. Where the heat goes. The balance includes heat conducted out through the inlet face.

## 3. Pressure drop

| Re | Channel, computed (bar) | Inlet and outlet losses, formula (bar) | Total (bar) | Measured (bar) | Difference | Paper's prediction (bar) |
|---:|---:|---:|---:|---:|---:|---:|
| 226 | 0.050 | 0.005 | 0.055 | 0.045 | +23 % | 0.062 |
| 890 | 0.316 | 0.078 | 0.394 | 0.305 | +29 % | 0.373 |
| 1454 | 0.650 | 0.229 | 0.880 | 0.697 | +26 % | 0.738 |

Table 5. Pressure drop, finest grid. The losses use the paper's formulas with loss coefficients of 1, which sum to ρu²; the shallow-to-deep plenum loss is left out because its size is not given.

What can and cannot explain the gap:

- **Flow rate.** The stated 4 % uncertainty changes the total by about 5 %.
- **Channel width.** A width 5 % larger (243 instead of 231 µm) lowers the total by 11 to 12 %. The paper gives no tolerance.
- **Losses.** With a sharp-edged inlet coefficient of 0.5 instead of 1, the losses fall by a quarter: 2 % of the total at Re 226 and 7 % at Re 1454.
- **Not enough alone.** No single item above covers 23 to 29 %; together they could. This is not established: the plenum size, pressure-tap positions and measured channel dimensions are missing.

### 3.1 One change at a time

Each run below changes one input of the coarse-grid baseline at the same Reynolds number. The coarse grid is used because the three-grid uncertainty is 0.7 % or less (Table 7). Each run went 600 iterations; over the last 100 the thermocouple rises moved by 0.09 K or less and the pressure drop by 0.03 % or less. Heat balances within 0.1 %. Inputs and outputs are in [results/sensitivity.json](results/sensitivity.json) and [results/sensitivity.csv](results/sensitivity.csv).

| Item | Change | Re | Channel Δp | Rise T1 to T4 | Total Δp against measured, losses K = 1 / sharp edge / none |
|---|---|---:|---:|---|---|
| Baseline | as Sections 1 to 3 | 226 / 890 / 1454 | | | +21.7 / +28.5 / +25.4 %; +19.0 / +22.1 / +17.2 %; +10.9 / +2.8 / −7.5 % |
| Inlet and outlet losses | Kc2 = 0.5 (sharp edge) instead of 1, Ke2 = 1 | all | no run | no effect | −2.7, −6.4 and −8.2 points |
| Property variation | viscosity and conductivity fixed at the inlet temperature | 226 | +97.0 % | +5.2 to +7.0 % | +129.2 % |
| | | 890 | +37.8 % | +5.2 to +5.9 % | +67.3 % |
| | | 1454 | +27.7 % | +4.4 to +5.9 % | +51.0 % |
| Developing flow | already resolved: uniform inlet velocity, coarse-grid solver within 1.2 % of Shah and London's apparent friction (Table 6) | 226 / 890 / 1454 | developing part 2.6 / 9.5 / 14.4 % of the channel Δp | | removing it is not physical for a channel fed from a plenum |
| Reading of the data | inlet 15 °C (paper's text) instead of 17.0 / 16.4 / 14.6 °C from the figures | 226 | +11.0 % | −1.7 to −2.5 % | +35.2 % |
| | | 890 | +7.5 % | −0.8 to −1.0 % | +38.1 % |
| | | 1454 | −2.1 % | +0.2 to +0.3 % | +22.8 % |
| Channel size | width 243 µm (+5 %) at the same pitch, half-rib 112 instead of 118 µm (pitch 231 + 2 × 118 = 467 µm) | 226 | −11.7 % | +1.0 to +1.7 % | +8.0 %; +5.5 % with sharp edge |
| | | 890 | −11.2 % | +1.5 to +1.7 % | +15.1 %; +9.1 % with sharp edge |
| | | 1454 | −10.9 % | +1.4 to +1.7 % | +12.9 %; +5.3 % with sharp edge |

Table 5a. One-change runs, coarse grid. Channel Δp and rise columns are changes against the baseline. The loss model is the paper's Eqs. 19–22 with the plenum velocities neglected, total = (Kc2 + Ke2) ρu²/2.

- **Inlet and outlet losses** cannot explain the gap at low flow. At Re 226 the computed channel alone is 10.9 % above the measured total.
- **Property variation** is not the cause. Viscosity falling with temperature is already in the baseline. Without it the pressure drop doubles at Re 226, so leaving it out moves the result the wrong way.
- **Developing flow** is in the model and matches theory. It is not a set-up error.
- **Reading of the data.** The paper defines Re on the inlet velocity and the viscosity at the measured inlet temperature (its Eq. 2). Its flow range, 93.5 to 1136.4 ml/min for Re 139 to 1672, gives an inlet of 15.0 to 15.3 °C. The reduction assumes that Fig. 7a gives absolute temperatures despite its T_th − T_in label. The inferred offsets from Fig. 6a (17.0, 16.4 and 14.6 K) are assumed inlet temperatures in °C. With 15 °C instead, the pressure gap grows at Re 226 and 890, so this reading does not explain it.
- **Channel size** reduces channel pressure drop by 11 to 12 % for about 5 % extra width. Other changes can increase the error substantially. At Re 226 the total pressure-drop error rises from +21.74 % to +35.17 % with a 15 °C inlet and to +129.23 % with constant properties. Widening the channel increases the temperature-rise errors, so it cannot explain both misses at once. The paper gives the width as 231 µm without a tolerance and the depth as 712 µm in the text and 713 µm in Table 1.
- **Verdict.** The pressure drop is a miss with a plausible but unproven cause: a channel some 5 % wider than drawn, plus an inlet loss coefficient nearer 0.5 than 1. The temperature rise is a miss without an identified cause in these five items; the paper's own model has the same miss.

At Re 890 and 1454 this work is also above the paper's predicted pressure drop, by 6 and 19 %. The paper's grid had 22 × 43 nodes over the whole unit cell, too coarse for the inlet region; that is a likely cause but has not been tested.

## 4. Verification

| Run | Developed f Re, near outlet | Theory | Apparent f Re, whole channel | Theory |
|---|---:|---:|---:|---:|
| Unheated, Re 1454, coarse | 17.21 | 17.21 | 20.34 | 20.11 |
| Unheated, Re 1454, medium | 17.24 | 17.21 | 20.42 | 20.11 |

Table 6. Friction without heating, against Shah and London's laminar duct values [2]. The developing-flow constants are interpolated between aspect ratios 0.2 and 0.5.

| Re | Quantity | Coarse | Medium | Fine | Behaviour | U, fine grid |
|---:|---|---:|---:|---:|---|---:|
| 226 | rise at T1, K | 40.29 | 40.27 | 40.28 | oscillatory | 0.02 % |
| 226 | rise at T2, K | 52.16 | 52.14 | 52.12 | monotonic, order 0.9 | 0.12 % |
| 226 | rise at T3, K | 63.36 | 63.37 | 63.32 | no trend | range 0.07 % |
| 226 | rise at T4, K | 73.25 | 73.29 | 73.23 | no trend | range 0.08 % |
| 226 | channel pressure drop, bar | 0.0499 | 0.0501 | 0.0502 | monotonic, order 1.2 | 0.65 % |
| 890 | rise at T1, K | 25.70 | 25.69 | 25.70 | no trend | range 0.02 % |
| 890 | rise at T2, K | 32.53 | 32.49 | 32.50 | oscillatory | 0.05 % |
| 890 | rise at T3, K | 37.79 | 37.75 | 37.75 | oscillatory | 0.06 % |
| 890 | rise at T4, K | 42.43 | 42.38 | 42.38 | oscillatory | 0.07 % |
| 890 | channel pressure drop, bar | 0.3135 | 0.3152 | 0.3161 | monotonic, order 1.7 | 0.46 % |
| 1454 | rise at T1, K | 22.14 | 22.15 | 22.17 | no trend | range 0.13 % |
| 1454 | rise at T2, K | 27.95 | 27.93 | 27.95 | oscillatory | 0.03 % |
| 1454 | rise at T3, K | 32.24 | 32.23 | 32.23 | oscillatory | 0.02 % |
| 1454 | rise at T4, K | 36.07 | 36.07 | 36.05 | no trend | range 0.06 % |
| 1454 | channel pressure drop, bar | 0.6445 | 0.6480 | 0.6501 | monotonic, order 1.5 | 0.61 % |

Table 7. Grid study by ITTC 7.5-03-01-01, with the fine-grid GCI at a safety factor of 1.25. "Range" is the spread of the three grids where no trend exists.

Solid-side and fluid-side heat flow agree within 0.06 % at the copper surface. A repeated run with the same partition gives bit-identical monitor values over its 100 iterations.

## 5. Run record

- 5 ranks on a shared 16-core machine; a fine-grid run took 16 to 34 min from the medium solution.
- GAMG alone needed over 100 sweeps per pressure solve on these stretched cells. PCG with a GAMG preconditioner ran 2.6 times faster with the same answer.
- Set-up, manifest and partition checksum of each run: `results/runs.json`.

```sh
python make_case.py <runs>/re890_coarse --re 890 --grid coarse --run
python make_case.py <runs>/re890_fine --re 890 --grid fine --start-from <runs>/re890_medium --end 200 --run
python reduce.py <runs> results && python plot.py <runs> results
```

## 6. Next step

To reproduce Section 3.1, use a fresh runs directory and the matching folder for each switch. Run these commands from this directory with OpenFOAM available.

```sh
runs=./sensitivity-runs
for re in 226 890 1454; do
    python make_case.py "$runs/re${re}_coarse" --re "$re" --grid coarse --run
    python make_case.py "$runs/sens_tin15_re${re}" --re "$re" --grid coarse --t-in 15 --run
    python make_case.py "$runs/sens_w243_re${re}" --re "$re" --grid coarse --width-um 243 --run
    python make_case.py "$runs/sens_const_re${re}" --re "$re" --grid coarse --const-props --run
done
python sensitivity.py "$runs" results
```

The reducer checks each finished case against the coarse baseline settings at the named Reynolds number, including the refinement factor and heater power. Only the requested switch may change the inlet temperature, channel width or property model. Inlet speed and volume flow must follow the resulting hydraulic diameter and inlet viscosity. The original baseline records in `results/runs.json` predate both switch fields and use 231 µm and variable properties.

At least one finished baseline and four finite thermocouple readings per included run are required. Missing or unfinished variants are skipped. If the runs directory is missing, no baseline has finished or a row is invalid, the reducer leaves both reports intact.

HT-05 meets the numerical limits against theory. Its operating conditions and settling remain unverified. For a second measured micro-channel case, choose one that reports channel dimensions with tolerances and plenum geometry.

## References

1. Qu, W., Mudawar, I. (2002). Experimental and numerical study of pressure drop and heat transfer in a single-phase micro-channel heat sink. Int. J. Heat Mass Transfer 45:2549-2565. https://engineering.purdue.edu/mudawar/files/articles-all/2002/2002_1.pdf
2. Shah, R. K., London, A. L. (1978). Laminar Flow Forced Convection in Ducts. Academic Press.

## Continual improvement

- Prefer micro-channel benchmarks that publish measured channel dimensions with tolerances, plenum geometry and pressure-tap positions; without them a pressure-drop miss of this size cannot be assigned to one cause.
- Keep the one-change switches in `make_case.py` for every future set-up question, so that each candidate cause is a run rather than an estimate.
