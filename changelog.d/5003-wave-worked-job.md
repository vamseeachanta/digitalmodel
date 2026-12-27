- wave_loads (#5003): the wave lookup table is checked against Dean (1974),
  CERC Special Report No. 1. The drag columns reproduce Dean's stream-function
  values (Example 7-a `F_D'` 5.041 against 5.04). The inertia columns use the
  local acceleration du/dt; Dean uses Du/Dt (Case 7-B peaks +3.8 % force,
  +4.8 % moment, continuous peak against continuous peak; +4.8 % / +5.7 %
  against Dean's largest tabulated value, which samples 50° and 75° and misses
  the peaks near 67° (force) and 56° (moment)). New `lookup.dean_scales` gives
  Dean's dimensionalizing constants for the single-term columns; it refuses
  finite inputs whose constants come out 0 or infinite.
