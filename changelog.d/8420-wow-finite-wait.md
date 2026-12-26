- orcaflex.weather_window (#8420): `WoWEstimate.estimate_wow_hours` raises
  ValueError when the operability fraction gives no finite wait (a subnormal
  `operability_pct` that overflowed to inf or underflowed to ZeroDivisionError).
  The weather-window atlas moves to basis `528c1c6fefa5`; its grid and
  validation are byte-identical to `8d28814d2334`.
