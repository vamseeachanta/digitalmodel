- solvers.openfoam.hull_domain (#2033): `build_hull_domain` places the inlet
  `upstream_lpp` lengths ahead of the bow and the outlet `downstream_lpp`
  lengths behind the stern, read from the hull bounding box in case
  coordinates. Before, both planes were placed about the aft perpendicular, so
  the default 2.0 Lpp forward clearance was about 1.0 Lpp. Every emitted hull
  case gets a longer background domain (1028.3 m to 1189.5 m on a 158.2 m
  hull); non-finite or non-positive clearances are refused.
