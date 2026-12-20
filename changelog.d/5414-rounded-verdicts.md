- Rounded values no longer decide a verdict, a limit check or a branch (#5414). The
  mooring chain, wire rope, synthetic rope and connector catalogues and the riser pipe
  catalogue keep the full MBL, WLL, proof load and burst and collapse pressures. Before, they
  stored these to 0.1 kN or 0.1 MPa and selected on that value: a 56 mm R3 chain with an MBL
  of 413.952 kN, stored as 414.0, was offered for 414.0 kN. 63 of 204 chains, 19 of 108 wire
  ropes and 260 of 690 pipes were affected. Selection now uses `within_limit`, so float noise
  (212.39999999999998 for 212.4 kN) still meets the requirement. `concept_screening` gates and blends on
  the full suitability score; a score of 0.004 is no longer gated as zero.
  `subsea.pipeline.pressure_loss` picks the flow regime on the full Reynolds number and
  reports it as `flow_regime`; the retained worksheet numbers keep their rounding.
  `lateral_buckling` checks the anchor length range on the full value. The warm-start
  launch decision compares the full expected value with the full margin; an EV of 200.0
  against a margin of 200.4 is now `COLD_BY_EV`, and the plan shows one decimal when the
  whole numbers would read equal. The plate buckling solver in
  `infrastructure.base_solvers.structural` keeps the full reduced slenderness for the
  formula choice at 1.0 and the resistance; its usage factors can change in the second
  decimal. `common.limits.display_round` rounds a value for a report without showing the
  limit beside the other verdict.
