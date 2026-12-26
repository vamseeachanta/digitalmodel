- riser_database.landing_string_joints (#7294): `tension_screen` takes an
  optional signed `wall_contact["build_rate_deg_per_30m"]`. The wall normal
  force per metre becomes `sqrt((a T sin(theta))^2 + (W sin(theta) - b T)^2)`
  with the inclination varying along the string, and an inclination outside
  0 to 90 deg at the bottom is refused.
