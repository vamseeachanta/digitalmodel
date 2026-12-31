- riser_fatigue.buoyancy_screening (#1947): `BuoyancyLayout` takes optional
  `module_lengths_m` and `module_uplifts_N`, one positive value per module, so
  layouts with mixed module sizes rank beside uniform ones. The scalar length
  and uplift fields hold their means; `total_net_buoyancy_N` gives the summed
  uplift and `module_starts_m` / `end_m` use each module's own length.
