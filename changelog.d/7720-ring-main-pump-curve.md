- process_piping.floater_screen (#7720): `ring_main_mesh` takes
  `supply_pump_curves`, further supply nodes on a pump curve the caller
  supplies (flow and head points, heads not rising with flow). The Newton
  iteration on the fixed-head flows takes the target head from the curve, and
  the result lists `pump_operating_points`. An operating point outside the
  supplied flows is refused. `fire_water_demand` refuses a pump check with
  such supplies.
