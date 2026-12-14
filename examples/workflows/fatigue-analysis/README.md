# Fatigue Analysis

Computes cumulative Miner fatigue damage from direct S-N cycle bins using a bundled DNV C2 seawater cathodic-protection curve row.

The example gives a Miner sum of 2.1784, which exceeds the criterion of 1.
For the stress ranges of 120, 80 and 45 MPa, the calculated lives are
460,740.162, 2,087,133.789 and 37,062,751.274 cycles respectively. The sum is
500,000 / 460,740.162 + 2,000,000 / 2,087,133.789 + 5,000,000 / 37,062,751.274.
These results use the bundled CSV coefficients; they do not establish a
component service life without a representative load history.

Run:

```bash
uv run python -m digitalmodel examples/workflows/fatigue-analysis/input.yml
```

Expected outputs are written to `examples/workflows/fatigue-analysis/results/`, including the resolved result configuration `input.yml`.
