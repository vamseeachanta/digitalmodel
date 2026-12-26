- naval_architecture.hull_girder_strength (#6254): `ultimate_strength_check`
  divides M_U by gamma_M x gamma_DB per IACS UR S11A.5.4: 1.05 x 1.15 = 1.2075
  hogging (the default `condition`) and 1.05 sagging (was one gamma_R of 1.1).
  `gamma_db` takes an agreed lower hogging value; an explicit `gamma_r` still
  sets the total factor and excludes `gamma_db` or a custom `gamma_m`.
  The check converts NumPy scalars before arithmetic and refuses invalid
  inputs, zero or subnormal factored capacity and non-finite results.
