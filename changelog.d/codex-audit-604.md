- `marine_ops.alpha_factor.wave_alpha_factor` now selects the longer period row when a
  higher-precision duration rounds down to a row boundary. It rejects periods
  above 72 h and design wave heights below 1 m even when they round to the limit.
