- `WoWEstimate.replay_wow_hours` now averages over every sample as a start.
  Starts with no window left in the record count their wait to the record end
  (a lower bound) and are reported as `censored_starts` and `censored_share`.
  A longer operation or a lower Hs limit no longer shortens the mean wait
  (issue 6410). Booleans, None and text inputs are refused.
