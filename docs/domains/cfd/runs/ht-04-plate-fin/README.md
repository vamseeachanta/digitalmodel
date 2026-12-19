# HT-04: plate-fin heat sink in an air duct, conjugate heat transfer

**Result: pass.** On the fine grid the junction-to-air resistance is 1.7 %, 2.4 % and 0.4 % above the measured value at 5.53, 8.81 and 11.47 m/s (limit 5 %). Its grid uncertainty is 1.4 %, 1.3 % and 1.8 % (limit 3 %).

Two cautions. Part of the total, 0.5 K/W, is a data-sheet value added afterwards; the solved part alone is 2.8 %, 4.2 % and 0.8 % high. The parts are less certain than the total: up to 5 % for the fins and 14 % for pressure drag.

## 1. Case

Extruded aluminium heat sink, 14 fins, let into the floor of a 74.7 × 130.7 mm air duct and heated by a power transistor [1]. Air and aluminium are solved together with `chtMultiRegionSimpleFoam` (OpenFOAM v2606), k-ω SST, half the duct.

| Item | Value |
|---|---|
| Base, length × width × thickness | 57.2 × 41.4 × 8.400 mm |
| Fins | 14, height 21.8 mm, thickness 1.000 mm, gap 2.108 mm (paper: 2.1, rounded) |
| Aluminium; air | 209 W/m/K; constant properties of the paper |
| Heated patch under the base | 1.555 cm², centred, 15.1 × 10.3 mm |
| Junction to case | 0.5 K/W, transistor data sheet, added after the run as in the paper |
| Inlet turbulence | 5 %, viscosity ratio 10: assumed, the paper gives none |
| Left out | radiation, buoyancy, heat loss through the holder |

Table 1. Set-up.

**Operating points come from the original paper's Table 2, not from the programme.** The programme listed 5.47, 8.59 and 11.23 m/s from a secondary page whose table gives one power out of line. The original is consistent: each speed has one flow, power, air temperature and measured resistance. The speeds used here are the paper's flow divided by its duct area: 5.53, 8.81 and 11.47 m/s.

| Grid | Cells | Cells across a fin gap | Cells through a fin |
|---|---:|---:|---:|
| Coarse | 572 788 | 12 | 3 |
| Medium | 1 304 772 | 16 | 4 |
| Fine | 2 721 198 | 20 | 5 |

Table 2. Grids, refined by 1.3 in every direction. The fine grid is 2.7 million cells instead of the planned 4.8 million, which keeps the three grids within the time available; memory was not the limit.

## 2. Thermal resistance

| Air speed (m/s) | Power (W) | Measured (K/W) | Coarse | Medium | Fine | Finest grid against measured |
|---:|---:|---:|---:|---:|---:|---:|
| 5.53 | 56.64 | 1.31 | 1.351 | 1.340 | 1.333 | +1.7 % |
| 8.81 | 82.36 | 1.14 | 1.189 | 1.175 | 1.167 | +2.4 % |
| 11.47 | 85.07 | 1.08 | 1.101 | 1.092 | 1.085 | +0.4 % |

Table 3. Junction-to-air thermal resistance.

![Resistance](results/resistance.png)

Figure 1. Total resistance, and its parts beside the paper's own resistance model.

### Parts

| Air speed (m/s) | Junction to case, data sheet | Base and spreading: this work / paper's model | Fins to air: this work / paper's model | Solved part alone against measured |
|---:|---:|---:|---:|---:|
| 5.53 | 0.500 | 0.198 / 0.150 | 0.635 / 0.553 | +2.8 % |
| 8.81 | 0.500 | 0.197 / 0.150 | 0.469 / 0.450 | +4.2 % |
| 11.47 | 0.500 | 0.197 / 0.150 | 0.388 / 0.400 | +0.8 % |

Table 4. Parts of the resistance (K/W). The last column removes the 0.5 K/W that is not computed, from both sides.

- **Base.** The computed base resistance is 0.197 to 0.198 K/W at all three speeds, about 30 % above the paper's model value of 0.150. Only the total was measured, so the test does not show which is right.
- **Fins.** The computed value is 15 % above the paper's model at the lowest speed, 4 % above at 8.81 m/s and 3 % below at the highest.
- **Total.** The computed total is closer to the measurement than the paper's model, whose parts add up to 8 %, 4 % and 3 % below it.

![Fields](results/fields.png)

Figure 2. Temperature rise at mid-length and air speed at half fin height, 8.8 m/s.

## 3. Verification

| Speed (m/s) | Quantity | Coarse | Medium | Fine | Behaviour | U, fine grid |
|---:|---|---:|---:|---:|---|---:|
| 5.6 | R, junction to air | 1.3510 | 1.3402 | 1.3329 | monotonic, order 1.5 | 1.4 % |
| 5.6 | R, base | 0.2017 | 0.1993 | 0.1980 | monotonic, order 2.3 | 1.2 % |
| 5.6 | R, fins to air | 0.6494 | 0.6409 | 0.6349 | monotonic, order 1.3 | 2.9 % |
| 5.6 | drag coefficient | 0.7500 | 0.7661 | 0.7730 | monotonic, order 3.2 | 1.6 % |
| 5.6 | drag, pressure part | 0.3557 | 0.3723 | 0.3809 | monotonic, order 2.5 | 4.1 % |
| 5.6 | drag, friction part | 0.3944 | 0.3938 | 0.3920 | no trend | range 0.6 % |
| 8.8 | R, junction to air | 1.1893 | 1.1752 | 1.1668 | monotonic, order 2.0 | 1.3 % |
| 8.8 | R, base | 0.2010 | 0.1987 | 0.1974 | monotonic, order 2.4 | 1.2 % |
| 8.8 | R, fins to air | 0.4883 | 0.4765 | 0.4694 | monotonic, order 1.9 | 2.9 % |
| 8.8 | drag coefficient | 0.6481 | 0.6650 | 0.6774 | monotonic, order 1.2 | 6.5 % |
| 8.8 | drag, pressure part | 0.3453 | 0.3600 | 0.3715 | monotonic, order 0.9 | 14.4 % |
| 8.8 | drag, friction part | 0.3028 | 0.3050 | 0.3059 | monotonic, order 3.4 | 0.5 % |
| 11.5 | R, junction to air | 1.1014 | 1.0916 | 1.0848 | monotonic, order 1.4 | 1.8 % |
| 11.5 | R, base | 0.2005 | 0.1981 | 0.1969 | monotonic, order 2.3 | 1.2 % |
| 11.5 | R, fins to air | 0.4009 | 0.3935 | 0.3880 | monotonic, order 1.2 | 5.0 % |
| 11.5 | drag coefficient | 0.6146 | 0.6290 | 0.6410 | monotonic, order 0.7 | 10.9 % |
| 11.5 | drag, pressure part | 0.3396 | 0.3539 | 0.3651 | monotonic, order 1.0 | 13.3 % |
| 11.5 | drag, friction part | 0.2750 | 0.2751 | 0.2759 | no trend | range 0.3 % |

Table 5. Grid study by ITTC 7.5-03-01-01, with the fine-grid GCI at a safety factor of 1.25.

| Speed (m/s) | Grid | Heat at the fins against power | Carried by the air, just behind the heat sink | Carried by the air, duct outlet | y+ on the heat sink, mean / max | Swing of R over last 100 iterations |
|---:|---|---:|---:|---:|---|---:|
| 5.53 | fine | +0.14 % | +1.2 % | -5.2 % | 0.8 / 7 | 0.51 % |
| 8.81 | fine | +0.06 % | -1.2 % | -1.8 % | 1.1 / 9 | 0.03 % |
| 11.47 | fine | +0.12 % | -1.2 % | +0.7 % | 1.4 / 10 | 0.20 % |

Table 6. Heat balance, wall resolution and settling, finest grid at each speed.

- **Why the duct outlet is off.** The heat leaving the fins equals the supplied power, and the air just behind the heat sink carries it to within the 2 % accuracy of that station sum. The difference builds up further downstream, where air from the starting field is still being flushed out; the outlet had not settled when the runs ended. The resistances depend on the heat sink and the inlet air: they changed by 0.5 % or less over the last 100 iterations. At 5.53 and 11.47 m/s the fine-grid values were still falling slowly when the runs ended. The outlet temperature of these runs is not a result.
- **Pressure drag is the weakest number.** Its grid uncertainty is 4 to 14 %, and the source reports no drag to compare with. Drag and pressure drop from these grids are indicative only.
- **Wall treatment.** y+ on the heat sink averages 0.8 to 1.4 on the fine grid, with the largest values at the leading edges.
- **Not established:** the effect of the assumed inlet turbulence, and of radiation; neither was varied.

## 4. Lessons

- **Align small heat sources with the grid.** In the first runs the edge of the heated patch fell between grid lines, so each grid heated a slightly different area and the base resistance jumped by 1 %. The patch edge now sits on a fin face.
- **Start finer grids from the coarser solution.** Nearest-cell mapping with a search tree takes under a minute; `mapFields` and `mapFieldsPar` had not finished after eight and six minutes.
- **Keep the junction-to-case value separate.** It is 38 to 46 % of the total and is not computed, so it flatters any comparison of totals.

## 5. Reproduce

```sh
python make_case.py <runs>/v8.8_coarse --speed 8.8 --grid coarse --run
python make_case.py <runs>/v8.8_medium --speed 8.8 --grid medium --start-from <runs>/v8.8_coarse --run
python make_case.py <runs>/v5.6_medium --speed 5.6 --grid medium --start-from <runs>/v8.8_medium --end 260 --run   # fields are scaled to the new speed
python reduce.py <runs> results && python plot.py <runs> results
```

Runs used 8 ranks on a shared 16-core machine. Set-up, manifest and partition checksum of each run are in `results/runs.json`.

## References

1. Ventola, L. et al. (2016). Unshrouded plate fin heat sinks for electronics cooling: validation of a comprehensive thermal model and cost optimization in semi-active configuration. Energies 9(8):608. https://doi.org/10.3390/en9080608
