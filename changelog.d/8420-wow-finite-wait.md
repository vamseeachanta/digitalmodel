- orcaflex.weather_window (#8420): `WoWEstimate.estimate_wow_hours` raises
  ValueError when the operability fraction gives no finite wait (a subnormal
  `operability_pct` that overflowed to inf or underflowed to ZeroDivisionError).
