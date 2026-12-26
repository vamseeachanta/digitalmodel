- thermal.lumped_network (#7323 follow-up): ConvectionResult stores validated
  scalar values independently of the input arrays. `cylinder_resistance`, `fin_efficiency`,
  `fin_array_resistance`, `plane_wall_resistance`, `series_resistance` and the
  correlations raise `ValueError` instead of returning inf, an underflowed
  0 K/W or 0 W/(m2 K), or raising `ZeroDivisionError` or `OverflowError` from
  finite inputs. Inputs are checked with `digitalmodel.common.validate`, so
  `np.timedelta64`, integers too large for a float and unused fin geometry of
  the wrong type are refused, and `Decimal` and 0-d arrays are accepted.
