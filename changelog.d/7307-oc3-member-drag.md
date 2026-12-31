- floating_wind.oc3_orcaflex_spec (#7307): `build_oc3_spec` writes the HydroDyn member
  strip-theory drag (SimplCd 0.6) as diagonal hull quadratic damping about the origin at
  still water level, from `member_quadratic_damping`: surge and sway 339.726 kN/(m/s)^2,
  roll and pitch 1.498e8 kN.m/(rad/s)^2. Drag from wave and current kinematics and the
  surge-pitch coupling are not represented, and the source note says so.
