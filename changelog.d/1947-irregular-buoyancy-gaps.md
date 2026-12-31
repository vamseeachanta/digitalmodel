- riser_fatigue.buoyancy_screening (#1947): `BuoyancyLayout` takes optional
  `module_gaps_m`, one clear gap per adjacent module pair, so irregular module
  distributions rank beside uniform ones; `module_starts_m` and `end_m` give the
  module positions. Every layout field now refuses booleans, None, text, complex
  and time values with ValueError.
