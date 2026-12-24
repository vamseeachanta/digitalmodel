- geotechnical (#5832, step 5): `monopile_scour_lateral.head_stiffness_vs_scour`
  gives the secant head stiffness H / y_head and its ratio to the unscoured pile
  against scour depth over diameter, for general scour or a local conical hole
  (top width as a ratio of scour depth). It refuses a case that already has
  scour, NaN, negative or non-increasing ratios, scour at or below the toe, and a
  non-positive force; NumPy integer inputs are accepted. No published number changes.
