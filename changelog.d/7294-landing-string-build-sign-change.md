- riser_database.landing_string_joints (#7294): the build or drop torque loss
  of `tension_screen` is integrated along each joint and split where
  `W sin(theta) - b T` changes sign. A single midpoint value per joint lost
  the friction where the tension load cancelled the weight: one DP-6.625-04
  joint at 40 deg, 1 deg/30 m and mu 0.25 gave 5e-10 N m against 0.403 N m.
