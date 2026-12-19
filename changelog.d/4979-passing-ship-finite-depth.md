- passing ship (#4979, PS-04): `PassingShipCalculator` refuses a finite water
  depth. Its depth factor is an uncited placeholder that raises sway by 10 % at
  h/T = 1.2, where the image sum in `wang_passing_ship` raises it more than four
  times. Set `CalculationConfig.accept_placeholder_depth_factor` (or
  `accept_placeholder` on the functions) to obtain the placeholder value. The
  parametric sweep returns NaN peaks for a finite depth unless it is accepted.
