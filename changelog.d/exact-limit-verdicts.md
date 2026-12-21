- common.limits: new `within_limit` compares a value with its limit to 1e-9 relative, which
  covers floating-point rounding only. A demand exactly at its limit now passes in
  `api_external_collapse_check`, `api_combined_loading_external_check`,
  `api_combined_loading_internal_check`, `absolute_stability_check` (DNV-RP-F109),
  `berthing_energy`, `check_towing_gear`, `weld_fatigue_quickcheck`,
  `assess_weather_window` (Hs limit, window duration and workability target),
  `analyse_persistence`, `weather_window_operability`, the sliding check of
  `mudmat_bearing_capacity` and the P/(SE) = 0.385 limit of the B31.1 and B31.3 walls.
  `api_internal_pressure_check`, `slay_bending_check` and `dnv_pressure_containment_check`
  already did and use the same function. Utilisations and other reported numbers do not change.
- process_piping: an ordered wall of exactly D/6 is always refused. Rounding let some such
  walls through; ASME B31.3 304.1.2 gives its equation for t < D/6.
