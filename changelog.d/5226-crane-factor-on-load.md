- jumper_lift (#5226): `CraneConfig.dynamic_capacity_te` (SWL × dynamic factor,
  1.3 times the crane rating) is retired and refuses with the reason. The new
  `compute_crane_dynamic_utilisation` returns load × factor / SWL, per API Spec 2C
  3.1.2(a) (50 t × 1.3 / 77.5 t = 0.839). The jumper installation report's crane
  table shows the lift and dynamic utilisation instead of a dynamic capacity.
  The table uses the dynamic factor of the job, as the Go/No-Go evaluation does. Without
  a factor the calculation refuses.
