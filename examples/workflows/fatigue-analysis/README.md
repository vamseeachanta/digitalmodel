# Fatigue Analysis

Computes cumulative Miner fatigue damage from direct S-N cycle bins using a bundled DNV C2 seawater cathodic-protection curve row.

The example gives a Miner sum of 2.1784, which exceeds the criterion of 1.
For the stress ranges of 120, 80 and 45 MPa, the calculated lives are
460,740.162, 2,087,132.713 and 37,062,732.160 cycles respectively. The sum is
500,000 / 460,740.162 + 2,000,000 / 2,087,132.713 + 5,000,000 / 37,062,732.160.

The curve file holds log10 intercepts under the `Log a~` headings and the
slopes themselves under `m1` and `m2`. Its second branch (log10 a2 = 15.835,
m2 = 5) is the archive row's linear 6.83912E+15 and encoded 100000 = 10^5,
converted. Both branches meet the stated knee (10^6 cycles at 92.683 MPa)
within 0.001 in log10 N; the solver rejects a multi-slope row that fails this
check. The row cites the August 2005 edition, whose table is not held in this
repository.

These results use the bundled CSV coefficients; they do not establish a
component service life without a representative load history.

Run:

```bash
uv run python -m digitalmodel examples/workflows/fatigue-analysis/input.yml
```

Expected outputs are written to `examples/workflows/fatigue-analysis/results/`, including the resolved result configuration `input.yml`.
