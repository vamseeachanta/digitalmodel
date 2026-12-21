# HT-03: copper micro-channel heat sink, conjugate heat transfer

**Answer. The run is numerically sound but does not meet the programme's limits against the measurements.**

| Criterion | Limit | Result |
|---|---|---|
| Thermocouple temperature rise against measurement, three flows | 5 % | **not met**: up to 6.1 % high at Re 226, 13.2 % at Re 890 and 13.6 % at Re 1454 |
| Pressure drop against measurement, three flows | 10 % | **not met**: 23 to 29 % high |
| Grid uncertainty, three grids at each flow | 3 % | met: 0.5 to 0.7 % on channel pressure drop, about 0.1 % or less on temperature |

- **The solver is not the cause.** An unheated run gives the laminar friction of duct theory (Section 4). Heat balances to within 0.6 %.
- **The paper's own model misses the same limits.** Its temperatures are within 4.4 % of this work and it, too, reads above the thermocouples. The 5 % limit is tighter than the source achieved.
- **Pressure drop is the open question.** The computed channel alone, with no inlet or outlet loss, already reaches the measured total at Re 890. See Section 3.
- **Use.** Temperatures from this method are 1 to 14 % high on this benchmark. No correction is recommended until the pressure gap is explained, because both depend on the true channel size and flow.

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

Table 3. Temperature rise above the water inlet (K) at the four thermocouples, finest grid.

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

Run HT-05 with the same settings; its check is theory, which this method meets. For a second measured micro-channel case, choose one that reports channel dimensions with tolerances and plenum geometry.

## References

1. Qu, W., Mudawar, I. (2002). Experimental and numerical study of pressure drop and heat transfer in a single-phase micro-channel heat sink. Int. J. Heat Mass Transfer 45:2549-2565. https://engineering.purdue.edu/mudawar/files/articles-all/2002/2002_1.pdf
2. Shah, R. K., London, A. L. (1978). Laminar Flow Forced Convection in Ducts. Academic Press.
