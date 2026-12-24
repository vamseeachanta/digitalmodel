# S-lay lay table and report from one synthetic case

One command takes one S-lay case file to criteria checks, a lay table between
the near and far limits and a short HTML report:

```sh
uv run --python 3.12 --no-sources --with-editable . \
  python -m digitalmodel.installation.pipelay.lay_report \
  examples/workflows/pipelay-lay-table/C98-SLAY-SYN-01.yml --out lay_report_out
```

The command writes `C98-SLAY-SYN-01.html` and `C98-SLAY-SYN-01_results.json`.
No licensed program is needed. Nothing is published.

## Result for the synthetic case

- Touchdown from 120.0 m to 220.0 m behind the stinger tip passes every static
  criterion, at 5.0 m resolution.
- The near limit is set by sagbend von Mises stress: 403.0 MPa at 115.0 m against
  0.87 x 450 MPa = 391.5 MPa (DNV-OS-F101 (2012) simplified laying criteria).
- The far limit is set by top tension: 358.3 kN at 225.0 m against the synthetic
  tensioner capacity of 350.0 kN.
- Load case LC2, flooded pipe, fails: top tension 426.1 kN against 350.0 kN.
- Dynamic strains, stinger roller reactions, tension at the tensioner and
  touchdown bending with stiffness are NOT EVALUATED; they need a solver.
- The flooded sagbend stress is NOT EVALUATED: the existing stress function
  models an empty pipe, without internal pressure.

## Case file

Every quantity is `{value, unit, source}`. Accepted units are m and mm, N and kN,
Pa, MPa and GPa, and kg/m3. Any other unit, a missing input or an empty source
stops the run and names the key. Values marked SYNTHETIC are illustrative; none
is the rating or dimension of a real vessel or pipeline.

## Run time

The calculation and report take 0.01 s. The whole command takes about 1 s with
Python start-up, measured 19 Dec 2026 on a 4-core machine with a warm uv cache.

## Tests

`tests/installation/test_pipelay_lay_report.py` holds the hand calculations
(wet weight, base catenary, flooded tension), the unit error and the missing
input. `tests/installation/test_pipelay_lay_table.py` tests the limit search
with a fake model.
