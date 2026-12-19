- hull analysis (#4979, HL-02, HL-03): the forward-speed RAO remap interpolates
  phase through the complex RAO, so 170 and -170 deg give 180 deg, not 0. A
  missing phase stays missing instead of becoming zero, and a nonfinite speed or
  a nonpositive depth is refused. `HullCatalog.compute_accelerations` requires
  the centre of gravity; it was assumed at the origin.
