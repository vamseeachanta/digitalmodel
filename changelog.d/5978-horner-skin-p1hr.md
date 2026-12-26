- marine_ops.reservoir (#5978): `WellTestAnalysis.analyze_buildup_test` takes
  the skin from p1hr on the Horner line, with the finite producing-time term
  log10((tp + 1)/tp), and the flow efficiency as (p* - pwf - abs(m) s/1.151) /
  (p* - pwf), replacing 1/(1 + s). The first record added is pwf and stays out
  of the Horner fit; the later records are sorted by shut-in time. A drawdown
  p* - pwf within the fit's numerical resolution raises ValueError. The rate,
  tp, every shut-in time and every pressure must be real scalars
  (digitalmodel.common.validate); a bool, str, None, masked, complex, date or
  time value, including a NumPy timedelta64, raises TypeError.
