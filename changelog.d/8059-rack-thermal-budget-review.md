- thermal.rack_thermal_budget (#8059): the air leg reports `server_exhaust_temp_c` (supply plus
  the server rise) apart from the room's mixed return (`mixed_return_temp_c`, rise
  `mixed_air_dt_k`), so a bypassing surplus of supply air no longer understates the
  equipment-side temperature; the loss-of-cooling time uses `log1p`, so a near-adiabatic heat
  loss converges to the adiabatic time instead of collapsing to zero.
- thermal.rack_thermal_budget (#8059): the air leg states `server_inlet_temp_c` and
  `server_exhaust_temp_c` under both regimes: with supply below the server demand the
  shortfall is recirculated exhaust, so the exhaust equals the mixed return and the inlet
  sits a server rise below it; the two regimes meet at the demand flow.
