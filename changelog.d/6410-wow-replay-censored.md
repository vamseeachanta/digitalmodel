- `WoWEstimate.replay_wow_hours` now averages over every sample as a start.
  A start after the last complete window in the record is right-censored and
  is charged the smallest wait any continuation allows: samples after the
  record end count as calm, so a calm tail costs 0 h. Censored starts are
  reported as `censored_starts` and `censored_share`, and the mean is a lower
  bound. A longer operation or a lower Hs limit no longer shortens the mean
  wait (issue 6410). Booleans, None, text, Decimal and array-valued
  `hs_limit` / `time_step_hours` are refused with ValueError. A Decimal
  `hs_limit`, 0-d or 1-element arrays and booleans (read as 1.0) were
  accepted before; a Decimal `time_step_hours` already raised TypeError.
  Hs series of bool, text or timedelta dtype, of object dtype, or holding
  None were accepted before: True was read as 1.0, text such as '3' as 3.0,
  a timedelta64 as its count of units, and a None sample became a NaN gap.
  They are now refused with ValueError.
