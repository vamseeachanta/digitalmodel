- `WoWEstimate.replay_wow_hours` now averages over every sample as a start.
  A start after the last complete window in the record is right-censored and
  is charged the smallest wait any continuation allows: samples after the
  record end count as calm, so a calm tail costs 0 h. Censored starts are
  reported as `censored_starts` and `censored_share`, and the mean is a lower
  bound. A longer operation or a lower Hs limit no longer shortens the mean
  wait (issue 6410). `hs_limit` and `time_step_hours` are checked with
  `digitalmodel.common.validate.positive`: booleans, None, text, time values
  (np.timedelta64 too), complex values, arrays of one or more elements and
  integers beyond float range are refused with ValueError; a Decimal,
  Fraction or 0-d numeric array is read as a float. Before, booleans and
  1-element arrays were read as numbers; None, text, time and complex values
  and a Decimal `time_step_hours` raised TypeError; and an integer beyond
  float range raised OverflowError.
  Hs series of bool, text, timedelta, datetime or complex dtype, of object
  dtype, or holding None were accepted before: True was read as 1.0, text
  such as '3' as 3.0, a timedelta64 as its count of units, a datetime64 as
  its count of units since 1970, a complex value as its real part (with a
  ComplexWarning), and a None sample became a NaN gap.
  They are now refused with ValueError.
