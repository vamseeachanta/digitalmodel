- passing_ship (#4979, PS-08, PS-10, PS-11, PS-12, PS-21): a current at or above
  the passing speed raises. `generate_time_history` refuses non-finite input, a
  window that does not run forward and one with fewer than two samples.
  `UnitConverter` refuses an unknown or mismatched unit and an unknown unit
  system. `HullSpec` and `PassingShipDimensions` need a `block_coefficient`; a
  derived displacement uses the declared water density and is marked by
  `displacement_derived`. `integration_tolerance` and `depth_modes` now take
  effect, and `num_points` and `max_iterations` give a warning when set.
  `EnvironmentalConfig.is_shallow_for(draft)` replaces `is_shallow_water`. The
  default quadrature tolerance is 1e-6 instead of a fixed 1e-4: yaw changes by
  less than 1e-8 relative in the published examples.
