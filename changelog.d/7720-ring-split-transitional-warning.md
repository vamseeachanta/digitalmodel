- fire-water ring split (#7720): `fire_water_demand` with a two-path
  `ring_main` now warns when a balanced path has 2300 <= Re < 4000, as
  `ring_main_network` and `ring_main_mesh` already did. The warning is taken
  from the final balanced paths, not the bisection trials. Before, 5.1 m3/h over
  two 120 m paths of 0.3 m bore at a viscosity of 1e-6 m2/s (Re 3006 in each)
  returned no warning. Flows and heads are unchanged.
