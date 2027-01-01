# Line pipe wall table runbook

Use `lookup` for catalogue sizes and interpolated estimates. Confirm an interpolated result with the supplied direct command. The table covers NPS 2 to 48, pressures from 1 to 50 MPa and depths from 10 to 3000 m.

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

For both ASME codes, collapse and propagation use API proxies. Each direct row identifies this with `api_proxy`. Lookup retains the comparison indices in `governing_by_code` and lists any governing proxy indices in `governing_api_proxies`. In this example API propagation at 13.463 mm governs both ASME comparisons. The overall `governing` and `governing_supported` results exclude proxies.

See [the sweep basis](line-pipe-sweep-basis.md) and `scripts/capabilities/build_line_pipe_sweep.py` for the calculation.

## Continual improvement

Repeat the direct comparison when the catalogue, load grid or calculation strategy changes.
