# Heat-transfer run monitor and stop rule

**Answer.** `digitalmodel.solvers.openfoam.heat_run_monitor` reads the solver log and the `postProcessing` tables of a running or finished OpenFOAM heat-transfer case and returns one of five verdicts: `continue`, `converged`, `stop_diverging`, `stop_stalled` or `not_evaluated`. It judges every residual, every balance, every balance term and every declared component on its own. Missing files, fields or columns, NaN or infinite values, a fatal error in the log and too few samples give `not_evaluated`, never `converged`. It has been run on hand-written replay fixtures only; no live solver output has been judged yet (issue #4833).

## Use

```
python -m digitalmodel.solvers.openfoam.heat_run_monitor <case> --spec monitor.yaml [--json report.json] [--exit-code]
```

The spec format is the one in `tests/solvers/openfoam/fixtures/heat_monitor/spec.yaml`. With `--exit-code` the process exits 0 for `converged`, 10 for `continue`, 20 for `stop_diverging`, 21 for `stop_stalled` and 30 for `not_evaluated`, so that a run script can stop the solver.

## Thresholds and their sources

| Threshold | Value | Source |
|---|---|---|
| Residual drop | 3 orders (default) | Programme rule 4, [cfd-programme-2026-12.md](cfd-programme-2026-12.md) section 5.1 |
| Heat balance | 1 % (default) | Programme rule 4 |
| Balance-term settling | balance tolerance x mean incoming flow of the last window | Derived: a smaller change of one term cannot by itself move the balance by more than its tolerance |
| Window length, number of abort windows | none | No published source; required input |
| Component tolerance, absolute or percent | none | No published source; required input |
| Mass or other balance tolerance | none | No published source; required input |

Table 1. Thresholds. A caller override of a default is recorded as "input" in the report.

## Rules

- **Residual.** Drop = log10(maximum initial residual of the first window / maximum of the last window). It passes at the required drop. It diverges when the window maxima of the last `abort_windows` windows rise strictly and the last exceeds the first-window maximum. It stalls when it has not passed and the last window maximum is not below the first of those windows.
- **Balance.** Imbalance = 100 |sum of signed terms| / sum of incoming terms, at the times common to all terms. It closes when the maximum over the last window is within tolerance. It diverges when the window means rise strictly over `abort_windows` windows and the last is outside tolerance. It stalls when it does not close although every term has settled.
- **Component.** It settles when the means of the last two windows differ by no more than its tolerance. A component is not judged for divergence.
- **Sign convention.** `sign: +1` marks a term whose positive value enters the region. The monitor does not infer the sign convention of any function object; the spec states it.

## Not verified

- No log or table from a live OpenFOAM v2606 run has been read. The fixtures follow the documented text formats; a column-name or layout difference in a real `wallHeatFlux`, `surfaceFieldValue` or `solverInfo` file would show as `not_evaluated`.
- Residuals are read from the log only; `solverInfo.dat` is not read.
- The window length and abort-window count that separate a slow run from a stalled one have not been calibrated on recorded runs.
