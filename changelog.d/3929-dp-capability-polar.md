- marine_ops.dp_capability (#3929, first slice): DP capability polar as one linear
  program per heading (largest environment level held, thrust limits only), with
  azimuth discs as inscribed polygons, fixed and tunnel thrusters, forbidden
  azimuth zones by sector splitting and the worst case over named failure groups.
  A zero scaled load gives an unlimited level only when the fixed load is held;
  in the worst case an infeasible group governs a feasible one at equal level.
  Polygon bound: between the disc results at cos(pi/n) and full azimuth limits
  (c q_disc <= q <= q_disc with no fixed load). Hand-checked tests; no published
  validation case or DNV-ST-0111 levels yet.
