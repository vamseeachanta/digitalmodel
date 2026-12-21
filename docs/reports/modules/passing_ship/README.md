# Passing-ship force calculator module analysis

The [module report](index.html) inventories the public API of
`src/digitalmodel/hydrodynamics/passing_ship`, checks the deep-water force
integrals against a closed-form hand integral, an independent quadrature and the
repository's Wang reference port, and records the review findings. The calculator
does not reproduce Wang (1975): sway is 2 pi/3 and surge 4 pi/3 times the
reference, and the yaw integrand differs. Finite-depth loads and physical
validation are `NOT_EVALUATED`.

## Rebuild

```sh
PYTHONPATH=src uv run --no-project --with numpy --with scipy --with pydantic --with pyyaml python scripts/reports/build_passing_ship_module_report.py --scratch "$REPORT_SCRATCH" --output-dir docs/reports/modules/passing_ship
```

Set `REPORT_SCRATCH` to a writable directory outside the checkout. Both
arguments are required. Only the five delivery files (`index.html`,
`results.json`, `changes.json`, `manifest.json`, `README.md`) are written to the
output directory; `build_worked_example.py` is not touched. The
[results](results.json) hold computed outputs at 10 significant digits, rounded to 1e-6 absolute. The
[manifest](manifest.json) binds all other delivered bytes and the exact source,
builder, styles and tests; it excludes itself. The
[change history](changes.json) matches the report revision table.

Run `tests/reporting/test_passing_ship_module_report.py`. Its hand values are
independent of API replay and byte-rebuild checks; coherently regenerated wrong
values fail the numerical oracle even when all manifest digests match.

## Section-shape worked example

`build_worked_example.py` builds `worked_example.html`, a synthetic check of
`s1_function` and `ds1_dx` against the polynomial S(x) = 1 - x^2/4 at
stations x = -2, -1, 0, 1, 2 m for L = 4 m (hand calculation H1). It writes only
that file to the selected directory:

```sh
PYTHONPATH=src uv run --no-project --with numpy --with scipy python docs/reports/modules/passing_ship/build_worked_example.py --output-dir "$TMPDIR/worked-example"
```

H1 requires S(-2 m) = S(2 m) = 0 and S(0) = 1 for S = a x^2 + b x + c, which
gives c = 1, b = 0 and a = -1/4 m^-2, so S = 1 - x^2/(4 m^2) and
dS/dx = -x/(2 m^2). Direct substitution gives S = (0, 3/4, 1, 3/4, 0) and
slopes (1, 1/2, 0, -1/2, -1) m^-1; the endpoint slopes are one-sided limits
from the interior. `tests/hydrodynamics/passing_ship/test_worked_example.py`
reads the rendered tables against H1 and checks identical rebuild bytes. S is a
dimensionless shape, not an area or a force.

## Revision history

| Revision | Date | What changed and why |
| --- | --- | --- |
| Initial | 2026-10-25 | Added the synthetic polynomial example and subprocess readback tests to expose its numerical basis and limits. |
| A | 2026-12-18 | Added the full module report, builder and rebuild test for #3326. |
