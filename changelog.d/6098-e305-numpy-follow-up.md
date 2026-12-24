- subsea.on_bottom_stability.e305_simplified (#6098 follow-up): `Case`, `dimensionless_ratios`,
  `evaluate_case` and the other callers now compute only with the validated Python floats, so a
  NumPy float16 input no longer gives a false demand pass and int8 inputs no longer wrap K
  (8 x 20 / 1 = 160, not -96). NumPy time types, Fraction and Decimal are refused, and bounds are
  checked before narrowing, so a tiny negative or a joint fraction just above one raises ValueError.
