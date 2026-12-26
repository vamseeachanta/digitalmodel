- `expected_demand_per_well` requires a nonnegative field life and rate, and at least one non-overlapping age band with `0 <= lower < upper` (#6020).
  Finite real values are an input requirement. Booleans, text and complex values raise `TypeError`. Invalid ranges, non-finite values and demand overflow raise `ValueError`.
  Before #6223, with one invalid input at a time, a NaN, -inf or negative field life returned 0 events and a +inf field life summed every band over its finite bounds.
  At the start of a band, a NaN or -inf lower bound was read as 0 and a +inf lower bound gave the band 0 years.
  At the end of a band, a NaN or +inf upper bound was clipped to the field life and a -inf upper bound gave the band 0 years.
  With positive overlap, a NaN, +inf or -inf rate returned NaN, +inf or -inf respectively. With zero overlap, all three returned NaN.
