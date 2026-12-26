- The OpenFOAM warm-start check (#7149) requires two volume readings in one
  interFoam log to measure mass drift. Missing or unknown layouts abort with
  `log_unrecognised` from the checkpoint on. The check validates alpha bounds,
  force values and cold references. Values on the mass-drift and viscous
  limits pass those checks.
