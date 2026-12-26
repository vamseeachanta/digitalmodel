- hydrodynamics.sloshing (#6296): `rectangular_tank_periods`, `oval_tank_periods`
  and `horizontal_cylinder_periods` refuse an `n_modes` that is not an integer
  >= 1 (bool refused) with `ValueError`, as `cylindrical_tank_periods` already
  did. They used to return `[]` for 0, -1 or NaN, give 3 periods for 2.5 and 1
  for `True`; `screen_tank` and `router` then raised `IndexError`. NumPy
  integers are still accepted.
  The sloshing entries of `docs/registry/implementation-map.yaml` carry the
  new line numbers and digests.
