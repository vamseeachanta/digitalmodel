# Riser Dynamics Task Runner Runbook (J1)

This one-page runbook covers running the free frequency-domain riser dynamics
task queue (`scripts/riser_capability/tasks.yml`) with a single command.

## 1. What to run

Run one task from the repository root:

```bash
PYTHONPATH=src uv run python scripts/riser_capability/run_task.py
```

The command selects the first `open` entry in
`scripts/riser_capability/tasks.yml`, runs
`digitalmodel.riser_frame.dynamics_fd.run_dynamic_case`, writes its
`riser_frame` result rows into `results/riser-capability/j1_dynamics_rows.csv`,
checks every acceptance band in the task entry, and updates the task status to
`done` or `failed`.

Optional flags:

- `--status`: prints the current counts (`open`, `done`, `failed`) without
  running a solver.
- `--all`: steps through every `open` task in order and stops immediately on
  the first failure.
- `--tasks PATH` / `--results PATH`: overrides the task YAML or output CSV path
  (for isolated trials).

## 2. How to read the answer

Each run prints a seven-line status block to standard output:

| Field | Meaning |
| --- | --- |
| `TASK` | Task id and `(riser_type / load_case / site)` executed. |
| `VERDICT` | `DONE` (exit 0), `ALL_DONE` (exit 0), `FAILED` (exit 1), or `FAILED_ITEMS_PRESENT` (exit 1). |
| `REASON` | Confirmation that all acceptance checks passed, or the exact check(s) that failed. |
| `METRICS` | Computed flag, per-case wall time (`wall_s`), fundamental period (`t1_s`), peak von Mises stress (`max_vm_mpa`), peak annual Dirlik wave fatigue damage (`max_wave_fatigue_per_year`), and maximum energy balance error (`energy_rel_error`). |
| `ROWS_WRITTEN` | Count of station rows written to the flat CSV table (`ResultRow.flat()` columns plus `task_id` and `wall_time_s`). |
| `REMAINING` | Remaining `open`, `done`, and `failed` counts in `tasks.yml`. |
| `NEXT_ACTION` | Exact next step: re-run the same command, stop because the list is finished, or stop and ask. |

Table 1. Standard output fields printed by `scripts/riser_capability/run_task.py`.

In the CSV table, every result field has a companion `<field>_reason` column.
A blank numeric cell with a nonblank `<field>_reason` marks a `not computed`
item (for example, `viv_fatigue_damage`, unmodelled events, or types without a
steel beam model). A `not computed` cell is never zero and never counts as a
pass. Every row records the solver linearisation limits in `notes`.

Re-running a task replaces its rows and retains other tasks' columns, including
review notes. A nonempty results file needs unique, nonblank column names,
a `task_id` column and a nonblank task ID on each complete row. The writer
rejects incompatible tables and unclosed quotes before replacing the file.

### Environment and strength checks

The Gulf of Mexico selection is an assumed proxy. The catalogue pairs NDBC
42002 scatter with API West-Central extremes even though the station lies
south of the region. A missing required regional current gives a gap. Only
an explicit configuration rule selects the operating current.

The extreme response grid includes the wave peak and the in-band motion
table frequencies. The solver halves the spacing two to five times. It
solves drag independently on each refined grid and compares the two most
recent responses. It reports strength only if peak rotation and every
station demand change by at most 0.5% on the last halving. This is a spacing
check over the modelled band. It does not bound the omitted spectral tails.
A spectrum with positive variance only at zero frequency has no Rayleigh
extreme and is refused.

### Wave fatigue checks

Each drag solve starts from the undisturbed wave velocity. At each station,
the solver checks the annual damage change when widening the frequency band
and when halving the spacing. Both changes must be at most 1% of the new
damage, using a floor of one millionth of the largest station damage. Each
check gets up to five steps. The solver keeps in-band motion-table frequencies,
adds points near natural frequencies in a retained high-frequency extension
and requires at least two spacing halvings. The default lazy-wave mesh uses
240 elements. If either check fails or drag fails to converge,
the wave fatigue field stays blank and its reason records the failure.

With more than 16 occupied cells, the default groups adjacent wave-height
rows up to 22% above the lowest height in each group. Cells in a group share
drag computed from their probability-weighted spectrum. The task runner
solves independent groups on up to three processes, then sums their damage
in the original order. Each cell retains
its own spectrum for damage. To check the effect of grouping, call
`scatter_fatigue_damage` with `linearise_per_hs_bin=False` for separate
drag solves. The grid tolerance does not bound this approximation.

## 3. When to stop and ask

Stop immediately and escalate to a senior engineer (do **not** retry, do **not**
edit acceptance bands in `tasks.yml`, and do **not** change `failed` to `done`
by hand) whenever any of the following occurs:

1. `VERDICT: FAILED` or `VERDICT: FAILED_ITEMS_PRESENT` (exit code 1).
2. `ERROR:` on standard error (exit code 2), such as a missing file, schema
   defect, or corrupted `tasks.yml`.
3. A supported operating case (`drilling`, `ttr`, `scr`, `slwr`) reports
   `computed=false`, `wall_s` above its task's `max_wall_time_s`, or
   `energy_rel_error > 1e-8`.
4. A task requires code design factors (API STD 2RD `C_f` or DNV-ST-F201
   partial factors), client/project metocean inputs, or a licensed time-domain
   solver (for example, dynamic rotations above 10 deg or unilateral seabed
   touchdown lift-off).

Repeat the command only while `VERDICT: DONE` and `REMAINING` shows `open > 0`.
Stop when `VERDICT: ALL_DONE` (or `open=0` and `failed=0`) appears.


## Continual improvement

Compare grouped and per-cell drag for new scatter tables before using the
grouped calculation for design decisions.
