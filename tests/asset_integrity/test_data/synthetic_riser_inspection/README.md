# Synthetic riser-joint inspection fixtures

**SYNTHETIC DATA.** Every value in this folder is written by
`scripts/ffs/generate_synthetic_riser_scans.py` from a fixed random seed and
simple physics. No reading is a field measurement, and nothing is fitted to or
copied from an inspection. Regenerate with:

```bash
python scripts/ffs/generate_synthetic_riser_scans.py
python scripts/ffs/generate_synthetic_riser_scans.py --check   # must print nothing
```

The data stand in for an ultrasonic wall-thickness inspection of steel
drilling-riser main tubes, 21.25 in [540 mm] outside diameter by 0.875 in
[22.225 mm] nominal wall, grade X80, with three auxiliary lines (B, C, D).

## Wall-thickness C-scan grids

Raw CSV, **no header or index**: rows = axial stations, columns = 64
circumferential stations, values = absolute wall thickness in **mm**. Empty
cells are unmeasured stations (NaN). Parse with
`GridParser.from_csv(path, input_units="mm")`.

| File | Rows | Axial pitch | Character |
|---|---|---|---|
| `ut_grid_scan-a_ds8.csv` | 375 | 32 mm | severe: a broad thin patch and pits, joint J01 |
| `ut_grid_scan-a_window_fullres.csv` | 500 | 4 mm | severe, full resolution: nine separated pits on sound wall |
| `ut_grid_scan-b_ds8.csv` | 407 | 32 mm | moderate: a shallow patch and pits, joint J02 |
| `ut_grid_scan-c_ds8.csv` | 375 | 32 mm | mild: sound wall with exactly two pits, joint J03 |

Sound wall is about 22 mm with mill variation and probe scatter; pits are
smooth Gaussian dimples with up to about 30 % wall loss.

## Registers

- `gml_results_register.csv`: one general-metal-loss result per scan, keyed by
  joint ID (J01 to J26), component (Line A is the main tube; Lines B, C and D
  are auxiliary lines) and scan location (End 1 and End 2 are the two ends of a
  main-tube joint). Life is (measured average wall - minimum required wall) /
  corrosion rate; the required wall is constant per component. Every row has
  the note `synthetic`.
- `flaw_register.csv`: weld flaw-register schema with three invented rows
  (length and depth in mm; type = ext/emb/int; string zones).
