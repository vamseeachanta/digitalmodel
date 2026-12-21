- Supplied inputs that were dropped without a message are now refused by name (#5484):
  `semisub_heave.HeaveInput` refuses `added_mass_t` > 0 when no member is fully submerged
  (the natural period read short; 0 is kept); `floating_platform_stability.compute_gz_curve`
  refuses `kg_m` without `kn_values`, and its docstring names `gm_m` as not used with
  `kn_values`; `spread_mooring_screen` refuses unknown keys at every level (`azimuth` for
  `azimuth_deg` fell back to the fairlead azimuth). Results for inputs that were already used
  are unchanged. The tests that borrow a neighbouring worldenergydata checkout now leave
  `sys.path` and `sys.modules` as they found them.
