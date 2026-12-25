- hydrodynamics.hull_library built-in hulls (#6747): each monohull
  displacement is assumed Cb x 1.025 t/m3 x L x B x T (FST and FPSO 0.85,
  LNGC 0.75, BOX 1.0; Cb values are assumed, not cited). SEMI-100 has no
  displacement, so its `displacement_ratio` is None.
- hydrodynamics.diffraction.resolver (#6747): with `estimate_inertia=True` and
  a built-in match, the vessel mass is the record's assumed Cb x the spec's
  `environment.water_density` x the target's L x B x T. Because Cb <= 1 it
  never exceeds the target's box in that water; the ledger basis says
  "assumed Cb". A SEMI-100 match without a supplied `displacement_t` or
  `block_coefficient` raises `MissingInertiaError` instead of using the 0.65
  box estimate. A supplied `displacement_t` (or `block_coefficient`, also
  times the spec's water density) now sets the mass ahead of any hull record.
  The density is read as `EnvironmentSpec` coerces it, so a template density
  written as text (`1.025e3`, which PyYAML leaves as a string) still works.
- `PrincipalDimensions` (#6747): `block_coefficient` must be in (0, 1]; a
  value above 1 (for example a percent typed as Cb) raises. All its numeric
  fields are checked with `digitalmodel.common.validate`: booleans, NumPy
  booleans, masked values, timedelta, datetime, complex values and text
  (including numeric text such as "0.5") raise ValueError; Python and NumPy
  integers and floats are accepted.
