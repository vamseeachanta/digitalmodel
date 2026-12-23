- structural.stress (#6316): `calculate_maximum_tension` counts the full
  outer-fibre bending stress M*ro/I (it counted half the inner-fibre value),
  the 0.2 % offset yield uses the line E*(strain - 0.002) and interpolates the
  crossing, and the strain-driven plasticity solver no longer adds plastic
  strain to the applied total strain.
