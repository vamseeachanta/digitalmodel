- wave_loads (#5003): the wave lookup table is checked against Dean (1974),
  CERC Special Report No. 1. The drag columns reproduce Dean's stream-function
  values (Example 7-a `F_D'` 5.041 against 5.04). The inertia columns use the
  local acceleration du/dt; Dean uses Du/Dt (Case 7-B peaks +4.8 % force,
  +5.7 % moment). New `lookup.dean_scales` gives Dean's dimensionalizing
  constants for the single-term columns.
