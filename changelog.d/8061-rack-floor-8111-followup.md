- `structural.equipment_support.rack_floor_load_screen` passes a thickness, load or
  leg ratio that sits exactly on its limit (`common.limits.within_limit`), and now
  sets `detailed_analysis_needed` when the slab thickness or the leg allowance is
  omitted (new `limit_exceeded` reports known exceedances alone). Its footprint is
  the mapping `{"depth": ..., "width": ...}`, which `structural.rack_floor_load`
  also accepts; a bare pair is refused there because the two screens read it in
  opposite orders. Its leg check is renamed `leg_load_utilisation`, and the
  moment check of `rack_floor_load` is renamed `concentrated_moment_utilisation`.
  Explicit `None` for an optional input is refused (#8061, #8111).
