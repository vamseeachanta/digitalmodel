- drilling_riser.riser_properties (#7102): `compute_joint_properties`,
  `compute_buoyancy_diameter_m`, `compute_soil_pressure_pa` and
  `mass_from_linear_density` raise ValueError when finite inputs overflow the
  float range, instead of returning inf. The drilling_riser module report
  adds revision D, `riser_properties` worked by hand.
  All values are synthetic inputs and results worked by hand.
