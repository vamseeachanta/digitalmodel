- solvers.openfoam.warm_start (#7149): `evaluate_checkpoint` runs the bounding
  and mass-drift checks only on a log holding the interFoam line named in
  `checks.ALPHA_LINE` (observed in OpenFOAM v2312). Without it the verdict is
  ABORT `log_unrecognised` from the checkpoint on, never OK. A non-finite
  volume fraction aborts, a value on the mass-drift or viscous limit counts as
  on it, and bad limits or reference values are refused.
