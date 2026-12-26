- The OpenFOAM warm-start check (#7149) requires two volume readings in one
  interFoam log with a positive initial fraction to measure mass drift.
  Matching layouts work across releases. Local extrema can overshoot without
  a bounding warning. Missing or unknown layouts abort with
  `log_unrecognised` from the checkpoint on. The check validates alpha bounds,
  force values and cold references. Values on the mass-drift and viscous
  limits pass those checks.
