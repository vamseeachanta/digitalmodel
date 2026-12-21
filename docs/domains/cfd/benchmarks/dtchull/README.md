# DTCHull benchmark: first run under the rerun rules

**Answer.** The OpenFOAM v2606 `DTCHull` tutorial ran end to end under `scripts/cfd/rerun_case.sh` at its default mesh, with the template unmodified apart from the write policy, decomposition and added function objects. Results:

- **Mesh and time.** 845 539 cells, 4 000 LTS iterations on 16 ranks, 2.92 h wall time.
- **Resistance.** Whole-model R_T is **31.74 N against the tank value of 31.8 N (-0.2 %)**. The final-window iterative uncertainty U_I is 2.4 % (half-range).
- **Disk.** The peak was 494 MB. 133 MB was kept with the final fields, or 2.2 MB without them.

The agreement does not validate the method: one grid, a rough-wall function, fixed attitude, and a friction and pressure split that differs from the tank's (Section 3). It proves the rules and the script.

## 1. Run

| Item | Value |
|---|---|
| Template | ESI OpenFOAM v2606 `tutorials/multiphase/interFoam/RAS/DTCHull`, MD5 list in `template-md5.txt` |
| Build | `_481094f-20260618 OPENFOAM=2606 version=2606` (apt package `2606.0~rc2`) |
| Host | class C: 2 × Xeon E5-2630 v3, 16 cores (32 threads), 31 GB ([rerun rules](../../rerun-rules.md), Table 2) |
| Decomposition | scotch, 16 ranks |
| Mesh | 845 539 cells; snappyHexMesh 339 s (serial) |
| Solver | interFoam, LTS (`localEuler`, maxCo 10), k-ω SST, `nutkRoughWallFunction` Ks 100 µm, half domain, fixed attitude |
| Iterations | 4 000 (tutorial default) |
| Wall time | Allrun 10 512 s (2.92 h), of which interFoam 10 105 s: 2.53 s per iteration, 2.99 µs per cell-iteration |
| Command | `rerun_case.sh --case $FOAM_TUTORIALS/multiphase/interFoam/RAS/DTCHull --np 16 --functions functions.txt --keep-final` |

Table 1. Run record. Full manifest in `manifest.json`.

## 2. Result against tank data

| Quantity | CFD (×2 for the half model) | Reference | Difference |
|---|---|---|---|
| R_T, final 400 iterations | 31.74 N | 31.8 N (C_T 3.670 × 10⁻³, Fn 0.218, free model) | -0.2 % |
| R_T, mean of iterations 2 001 to 4 000 | 31.9 N | 31.8 N | +0.4 % |
| C_T | 3.660 × 10⁻³ | 3.670 × 10⁻³ | -0.3 % |
| Viscous part C_V | 2.974 × 10⁻³ = 0.976 × C_F57 | ITTC-57 C_F 3.047 × 10⁻³ at Re 9.14 × 10⁶ | |
| Pressure part C_P | 0.686 × 10⁻³ | | |
| U_I (half-range, final 400 iterations) | 2.4 % on R_T; 14.6 % on the pressure part; 0.6 % on the viscous part | | |
| Hull y+ | min 2.8, mean 66, max 1 020 | wall-function range 30 to 100 | mean inside, extremes outside |
| Initial residuals at iteration 4 000 | p_rgh 5.3 × 10⁻⁵, k 1.4 × 10⁻⁴, ω 3.1 × 10⁻⁵ | 3 orders down | met for p_rgh and k |

Table 2. DTCHull result. Reference: [open-source and speed-ups](../../open-source-and-speed-ups.md), Section 1. Dynamic pressure basis ½ρV²S = 8 674 N per unit C_T for the whole model, with S = 6.243 m².

**Force history** (`forces.csv.gz`), as 500-iteration window means of the half-model drag:

| Iterations | Mean drag (N) | Half-range (N) |
|---|---:|---:|
| 1 001 to 1 500 | 14.80 | 0.95 |
| 1 501 to 2 000 | 16.39 | 0.54 |
| 2 001 to 2 500 | 15.93 | 0.51 |
| 2 501 to 3 000 | 16.13 | 0.74 |
| 3 001 to 3 500 | 15.86 | 0.56 |
| 3 501 to 4 000 | 15.91 | 0.39 |

- The viscous part holds at 12.90 to 13.04 N throughout.
- The window means after iteration 2 000 sit within ±0.8 % of their average.
- The envelope is not growing, so the run meets the settled rule. The 4 000-iteration default is just long enough.

## 3. Why this is not yet validation

1. **One grid.** No U_G. The next step is the triplet at about 0.35, 1 and 2.8 M cells.
2. **Rough wall.** The tutorial's `nutkRoughWallFunction` with Ks 100 µm raises friction. A smooth model hull at y+ 30 to 100 would read lower. Published smooth-wall, fixed-attitude OpenFOAM results on this condition read 7.5 to 10 % low ([open-source and speed-ups](../../open-source-and-speed-ups.md), Table 2).
3. **The split does not match the tank.**
   - With a typical (1+k) of about 1.1, the tank's viscous part would be about 3.35 × 10⁻³ and its residuary part about 0.32 × 10⁻³ (estimate).
   - The CFD has a lower viscous part and a higher pressure part. Part of the total agreement is therefore errors that cancel.
4. **Fixed attitude** against a free tank model: worth about 1 % on published evidence.
5. **y+ spans 2.8 to 1 020.** The wall function is outside its range on part of the hull.

## 4. Disk

| Item | Size |
|---|---|
| Peak scratch case at the end of the run (mesh, `0`, final time, decomposed and reconstructed) | 494 MB |
| of which `processor*` | 247 MB |
| One reconstructed time directory | 110 MB |
| Kept: `results.tar.zst` (logs, postProcessing, dictionaries) + summary + manifest + forces | 2.2 MB |
| Kept: `final.tar.zst` (mesh + final fields, zstd -19) | 131 MB |
| Tutorial's own write policy (every 100 iterations, no purge, all times reconstructed): 40 × 110 MB × 2 + mesh | about 9 GB (estimate) |

Table 3. Disk use. The rules cut the peak by about 18 times against the tutorial's own policy, and the kept record to 2.2 MB, or 133 MB with the final fields.

## Files

- `manifest.json`: build, hardware class, decomposition, mesh, wall times, disk.
- `summary.json`: force window statistics, y+, residuals.
- `forces.csv.gz`: half-model force history, every iteration.
- `functions.txt`: the wave probes and snapshots added to the template.
- `template-md5.txt`: the template as copied.
