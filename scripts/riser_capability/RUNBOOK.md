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

For strength and wave fatigue at every station, `run_dynamic_case` requires
at least the type default: 80 drilling, 60 TTR, 80 SCR or 240 SLWR
elements. For geometry studies, `build_model_from_adapter` accepts 4
(SLWR 16). Frequency
convergence alone cannot establish spatial resolution. Check mesh doubling
when changing the load case, motion or geometry.

For the operating SCR at Hs 2.238945 m and Tp 7.5 s with zero vessel motion
and an assumed factor of 0.44, the allowable stress is
448 × 2/3 × 0.44 = 131.413 MPa. The 80- and 160-element meshes both give
132.309 MPa at touchdown and fail with utilisation 1.00682.

For the operating SLWR with heading-zero `L02_OC4_semi_sub` motion, Hs 2.238945 m, Tp 7.5 s
and an assumed design factor of 0.45, the allowable stress is
448 × 2/3 × 0.45 = 134.4 MPa. The 240- and 480-element meshes give
138.166 and 138.153 MPa at touchdown. Both fail with utilisations of
1.02802 and 1.02792, respectively. This comparison applies to the worked
case only.

The extreme response grid includes the wave peak and the in-band motion
table frequencies. The solver halves the spacing two to five times. It
solves drag independently on each refined grid and compares the two most
recent responses. It reports strength only if peak rotation and every
station demand change by at most 0.5% on the last halving. This is a spacing
check over the modelled band. It does not bound the omitted spectral tails.
A spectrum with positive variance only at zero frequency has no Rayleigh
extreme and is refused.

### Wave fatigue checks

For an SCR check with `WaveScatterTable("one", [1.5, 2.5], [7, 9], [[1]])`,
set the operating factor to one, SCF to 3 and DFF to 10. Multiply annual
damage including SCF by design life and DFF. Both stations below fail
their respective wave fatigue checks on both meshes.

| Station | Vessel motion | Years | Design damage at 80 elements | At 160 elements |
| --- | --- | ---: | ---: | ---: |
| Hang-off | Heading-zero `L02_OC4_semi_sub` | 20 | 1.389573 | 1.389847 |
| Touchdown | Zero | 25 | 1.090962 | 1.090858 |

Each drag solve starts from the undisturbed wave velocity. At each station,
the solver checks the annual damage change when widening the frequency band
and when halving the spacing. Both changes must be at most 1% of the new
damage, using a floor of one millionth of the largest station damage. Each
check gets up to five steps. The solver keeps in-band motion-table frequencies,
adds points near natural frequencies in a retained high-frequency extension
and requires at least two spacing halvings. If either check fails or drag fails to converge,
the wave fatigue field stays blank and its reason records the failure.

Every occupied height and period cell has its own drag and stress response.
Cells share only the beam matrices and wave inputs for the grid. The solver
weights each fibre’s annual damage by cell probability, sums in table order
and takes the larger fibre total. Both boolean values of the legacy
`linearise_per_hs_bin` argument use separate solves.

For example, use the operating SCR with heading-zero `L02_OC4_semi_sub`
motion, Hs edges 1.75 and 2.25 m, Tp edges from 6 to 14.5 s at 0.5 s
intervals, and one count per cell. Set the operating factor, SCF and DFF
to one. Touchdown passes strength but fails wave fatigue. Annual damage
of 0.176221622 gives 1.057330 over six years. A separate pivoted solve
per cell on 1,001 uniform points from 0.15 to 3.2 rad/s plus the motion
knots gives 1.056416 over six years. Both exceed one, so the overall
touchdown status is `fail` even though VIV damage is unavailable.

Station selection matters. For the operating SCR without vessel motion,
`WaveScatterTable("one", [1.5, 2.5], [5, 7], [[1]])` gives touchdown damage
of 0.00012047242 per year at 2,849 frequencies. Touchdown alone converges
with a 0.08287% spacing change. With both default stations the spacing
change reaches 1.8517% at hang-off, so the result is **unconverged**.
The range change is 0.7108% in both runs. A separate uniform 2,001-point
grid over 0.15 to 3.2 rad/s gives 0.00012045703 per year at touchdown.
The 0.0128% difference at touchdown does not establish convergence at
hang-off. The case runner withholds wave damage if either station misses
the tolerance.

### Execution time

Large tables run independent cells on up to 16 threads. Set
`OPENBLAS_NUM_THREADS=1` for the timed runs, as in the test suite.
With GCC, CFFI and setuptools available, the first stochastic solve builds
a local C loop in a private temporary directory. It combines the banded
solve and velocity integration. Small pivots or an unavailable accelerator
select the pivoted SciPy solver. This can exceed the task time budget.
The task runner checks the same time limits with either solver.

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

Check mesh doubling for other load cases and compare wave fatigue against
independent time-domain calculations when qualified inputs are available.
