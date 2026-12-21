- structural.pipe_cross_section: `PipeCrossSection` now raises `ValueError` for impossible
  geometry (wall thicker than half the OD, non-positive OD or wall, negative coating
  thickness) and non-finite or non-positive densities. Before, OD 100 mm with a 60 mm wall
  gave a bore of -20 mm and 59.19 kg/m. A wall of exactly OD/2 is accepted as a solid bar.
  New steel-only section properties: `steel_area_m2`, `steel_second_moment_m4`,
  `steel_polar_moment_m4`, `steel_elastic_section_modulus_m3`,
  `steel_plastic_section_modulus_m3`, `steel_radius_of_gyration_m` and
  `get_section_properties()`. Mass, buoyancy and kN/m outputs of valid inputs are unchanged.
  Module report: `docs/reports/modules/pipe_cross_section/index.html`.
