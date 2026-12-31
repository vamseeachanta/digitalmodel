# Line pipe wall table: runbook

1. Work from the digitalmodel repository root with the project environment.
2. Edit only `scripts/capabilities/line_pipe_table.yaml` (sizes, grades, load grids, tolerance).
3. Run one command: `PYTHONPATH=src:. python scripts/capabilities/build_line_pipe_table.py`
4. It builds `src/digitalmodel/structural/analysis/data/line_pipe_table.json.gz` and then runs the grid test.
5. It uses free cores at low priority (about 3.5 min on 8 workers; `--workers N` overrides).
6. The printed JSON lists sizes, walls, grades, grid points, errors, run time and bytes.
7. Exit status 1 means the grid test failed: a largest error above `tolerance`, or an answer where the direct calculation has none.
8. Then lower `max_ratio` for that load in the YAML and run step 3 again.
9. Check that `bytes_gz` is below 1,000,000.
10. Test: `PYTHONPATH=src:. python -m pytest tests/capabilities/test_line_pipe_table.py -q` (about 1 min).
11. Ask: `from digitalmodel.structural.analysis.line_pipe_table import lookup`
12. `lookup("X65", 15, 500, nps=12)` gives `status` "listed": the direct results to 1e-7 mm.
13. `lookup("X65", 15, 500, od_mm=300)` gives "interpolated" and a `direct` command to run.
14. Loads, sizes or grades beyond the table give "outside the table" and no value.
15. Run the named direct command for a confirmed non-standard answer:
    `python scripts/capabilities/build_line_pipe_table.py --direct --od-mm 300 --grade 'X65' --pressure-mpa 15 --depth-m 500`
16. A `None` required wall has a reason: unsupported (validity limit), failed (no wall in the
    0.1 mm to D/2 search), or no result or a crossed D/t limit between grid points.
17. Wall utilisations at listed sizes are `load x k` and exact at any load in range.
18. The grid result in this build: pressure 1 to 50 MPa (21 points) and depth 10 to 3000 m
    (28 points), step ratio 1.25. Largest grid-test error 0.39 %; at ratio 1.6 it was 1.13 %.
19. The calculation and its basis are `build_line_pipe_sweep.py` and `line-pipe-sweep-basis.md`.
20. Do not edit the `.json.gz` by hand. Commit it with the YAML that built it.
