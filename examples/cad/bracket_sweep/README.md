# L-bracket design sweep (#5906)

`concepts_30.csv` holds 30 L-bracket concepts. It is a 2 x 3 x 5 grid: arm length 120 or 160 mm,
arm thickness 6, 8 or 10 mm, and five combinations (A to E) of width, flange height, flange
thickness and root fillet radius. All values are in mm. Concept ids run in grid order.

`results/results.csv` and `results/results.html` hold the ranked output of:

```bash
python scripts/cad/bracket_sweep.py --table examples/cad/bracket_sweep/concepts_30.csv \
    --out examples/cad/bracket_sweep/results --jobs 8
```

The notes at the head of the CSV, and below the HTML table, state the load case, the
material and allowable, the peak-stress exclusion zones, and the closed-form beam check and
two-mesh convergence check with their criteria and results. They also give the wall time and
the tool versions. Wall times depend on the machine. The committed run used 20 Arm (aarch64)
cores, CalculiX 2.24 and gmsh 4.15.2.
