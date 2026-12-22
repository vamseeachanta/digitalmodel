# Result precision: compare the value and its error bound, not the display

`digitalmodel.reporting.result_precision` decides whether a number meets a limit from the unrounded value and a
supplied absolute error bound. It starts no solver and supplies no bound, limit or tolerance of its own.

## Method

A quantity carries four error bounds in its own unit: native storage, recovery (averaging, extrapolation,
integration), serialization (export and parsing) and accumulation. Their sum is `B`, by the triangle inequality.
For a linear combination `y = sum(w_i x_i)` with exact weights, `B_y = sum(|w_i| B_i)`. The bound also holds for
correlated errors. It is an interval, not a statistical uncertainty.

| Result | Upper limit, y <= L | Lower limit, y >= L |
| --- | --- | --- |
| PASS | y + B <= L | y - B >= L |
| FAIL | y - B > L | y + B < L |
| INDETERMINATE | the interval crosses the limit | the interval crosses the limit |
| NOT_EVALUATED | a bound, its evidence or an identity field is missing | same |

Values, weights, bounds and limits are decimal strings; binary floats are refused. An unknown bound is `None`, not
zero. Display rounding (half to even) never changes the result. `rounding_sensitive` says that the displayed number
would have given a different decision.

## Example

`python examples/reporting/result_precision.py` prints both cases. All inputs are synthetic.

- 2 x 3 N - 4 N with bounds 0.1 N and 0.2 N gives 2 N, B = 0.4 N. The interval 1.6 to 2.4 N crosses a limit of
  2.2 N: INDETERMINATE.
- 10.04 N, exact, against 10 N: FAIL, although one decimal place displays 10.0 N.

## Limits

PASS covers only the stated interval and criterion. Solver, discretization and modelling errors are outside `B` and
need their own evidence. The helper does not check that the evidence strings are true.

Tests: `tests/reporting/test_result_precision.py`.
