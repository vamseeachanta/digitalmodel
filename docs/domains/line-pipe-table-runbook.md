# Line pipe wall table runbook

Use `lookup` for catalogue sizes and interpolated estimates. Confirm an interpolated result with the supplied direct command. The table covers NPS 2 to 48, pressures from 1 to 50 MPa and depths from 10 to 3000 m.

**Scope: seamless pipe only, with no corrosion allowance.** Every profile uses the seamless route (API RP 1111 collapse f_o = 0.70, DNV alpha_fab = 1.00) and the geometry default fabrication tolerance of 0.125 of the wall. Welded pipe needs a thicker wall. For NPS 36 X65 at 5 MPa and 100 m, the lightest passing wall is 22.225 mm; as UOE pipe (alpha_fab 0.85) its DNV propagation utilisation is 0.947 / 0.85 = 1.114. For NPS 24 X65 at 1500 m, API collapse needs 23.850 mm seamless and 25.594 mm with f_o = 0.60. Every `lookup` answer carries this statement in its `scope` field. The direct command uses the same seamless basis.

## Build and verify

1. From the repository root in the project environment, set the sizes, grades, load grids and tolerance in `scripts/capabilities/line_pipe_table.yaml`.
2. Run `python scripts/capabilities/build_line_pipe_table.py`. The builder sets its import paths, writes `src/digitalmodel/structural/analysis/data/line_pipe_table.json.gz` and includes a grid test by default.
3. Use `--workers N` to set the process count. Without a load average the default is one worker. Workers keep normal priority on systems without `os.nice`.
4. Check the printed JSON. The compressed file should be below 1,000,000 bytes. Exit status 1 from the grid test means an error above `tolerance` or an answer where the direct calculation has none. Reduce the corresponding `max_ratio` and rebuild.
5. Run `python -m pytest tests/capabilities/test_line_pipe_table.py -q` with the project installed.
6. Review the decompressed JSON before updating its digest with `python scripts/legal/check_identifiers.py --update-baseline src/digitalmodel/structural/analysis/data/line_pipe_table.json.gz`. Keep only the relevant digest change. Commit the reviewed table with its configuration. Worker count and elapsed times vary between builds.

The supplied grid uses a target step ratio of 1.25 with 21 pressures and 28 depths. The largest relative error among the 163,800 grid probes was 0.39%. The build records 24 pressure cases where the search could not bracket a required wall. Those entries have no wall result.

## Interpret a result

Import `lookup` from `digitalmodel.structural.analysis.line_pipe_table`. Give a nonblank grade, finite real pressure and depth, and either a positive NPS or a positive outside diameter in mm.

- `lookup("X65", 15, 500, nps=12)` returns `listed`. Required walls are stored to 1e-7 mm. For a catalogue size, wall utilisations equal load times the stored coefficient at any in-range load.
- `lookup("X65", 15, 500, od_mm=300)` returns `interpolated` with the direct command below. Direct calculation accepts a configured grade and positive finite OD, pressure and depth, including values beyond the grid.
- Unknown grades, unlisted NPS values and out-of-range loads or diameters return `outside the table`. The lower-level `interpolate_load` raises `ValueError` for a load outside its closed grid.
- A missing wall has a reason. The equation may be unsupported, the search from 0.1 mm to D/2 minus 0.1 mm may have failed, or interpolation may lack a neighbouring result or cross a D/t limit.

```text
python scripts/capabilities/build_line_pipe_table.py --direct --od-mm 300 --grade "X65" --pressure-mpa 15 --depth-m 500
```

For both ASME codes, collapse and propagation are API RP 1111 proxies, not ASME results. The ASME collapse rows use the API RP 1111 collapse resistance with f_o = 0.70; the repository's own ASME B31.4 strategy uses f_c = 0.80. Each direct row identifies this with `api_proxy`. Lookup retains the comparison indices in `governing_by_code` and lists any governing proxy indices in `governing_api_proxies`. In this example API propagation at 13.463 mm governs both ASME comparisons. The overall `governing` and `governing_supported` results exclude proxies.

See [the sweep basis](line-pipe-sweep-basis.md) and `scripts/capabilities/build_line_pipe_sweep.py` for the calculation.

## Continual improvement

Repeat the direct comparison when the catalogue, load grid or calculation strategy changes.
