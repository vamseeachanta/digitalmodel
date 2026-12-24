- `WoWEstimate.replay_wow_hours` now averages over every sample as a start.
  A start after the last complete window in the record is right-censored and
  is charged the smallest wait any continuation allows: samples after the
  record end count as calm, so a calm tail costs 0 h. Censored starts are
  reported as `censored_starts` and `censored_share`, and the mean is a lower
  bound. A longer operation or a lower Hs limit no longer shortens the mean
  wait (issue 6410). Booleans, None, text, Decimal and array-valued
  `hs_limit` / `time_step_hours` are refused with ValueError; Decimal and
  0-d or 1-element arrays were accepted before.
