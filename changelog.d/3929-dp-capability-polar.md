- marine_ops.dp_capability (#3929, first slice): DP capability polar as one linear
  program per heading (largest environment level held, thrust limits only), with
  azimuth discs as inscribed polygons, fixed and tunnel thrusters, forbidden
  azimuth zones by sector splitting and the worst case over named failure groups.
  Every heading first checks that the fixed load alone is held (level zero) in
  some allowed sector combination; if not, it is infeasible at level 0, even when
  an opposing scaled load would balance it at a higher level. A zero scaled load
  gives an unlimited level only when the fixed load is held; in the worst case an
  infeasible group governs a feasible one at equal level, and a group that loses
  every thruster is judged on the loads alone.
  The scaled load is normalised to unit length before the solve and q rescaled
  on return, so the level does not depend on the load's unit (HiGHS drops matrix
  entries below 1e-9); the balance is then checked in the caller's units.
  Polygon bound: between the disc results at cos(pi/n) and full azimuth limits
  (c q_disc <= q <= q_disc with no fixed load). Hand-checked tests; no published
  validation case or DNV-ST-0111 levels yet.
