- propeller-rudder and river loads (#4979, HY-11, PS-16): `soding_forces`
  refuses astern speeds, nonfinite input and thrust loading at or below -1, where
  it returned zero. The sweep workflow adds `regime`, `force_status` and
  `force_reason` to every row and leaves the forces blank outside the declared
  advance ratio range. `corrected_profile` keeps the flow depth of the profile it
  wraps, and `current_load` warns when that depth is unknown.
