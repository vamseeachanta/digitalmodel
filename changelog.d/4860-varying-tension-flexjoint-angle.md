- drilling_riser.riser_response (#4860): `solve_static_response` takes
  `bottom_tension_n` and solves the beam with effective tension varying
  linearly from the lower to the upper flex joint (finite differences checked
  against `solve_bvp` to 1e-4 and the taut-string hand calculation). The
  constant-tension model remains the default when it is omitted; it
  understates the lower flex-joint angle. `RiserResponse.small_angle_exceeded`
  flags angles above 10 deg. `compute_operating_envelope`,
  `watch_circle_limit` and `drift_off_screen` pass `bottom_tension_n` through.
  The 762 m worked configuration gains Table 4a: at 2 % offset the lower angle
  is 3.785 deg against 1.998 deg at constant mid-length tension, a violation
  of the assumed 2.0 deg mean limit.
