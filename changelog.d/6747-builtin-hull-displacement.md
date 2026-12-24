- hydrodynamics.hull_library built-in hulls (#6747): each monohull
  displacement is assumed Cb x 1.025 t/m3 x L x B x T (FST and FPSO 0.85,
  LNGC 0.75, BOX 1.0; Cb values are assumed, not cited). SEMI-100 has no
  displacement, so its `displacement_ratio` is None.
- hydrodynamics.diffraction.resolver (#6747): with `estimate_inertia=True` and
  a built-in match, the vessel mass is the record's assumed Cb x water density
  x the target's L x B x T, so it never exceeds the target's box; the ledger
  basis says "assumed Cb". A SEMI-100 match without a supplied
  `displacement_t` or `block_coefficient` raises `MissingInertiaError` instead
  of using the 0.65 box estimate. A supplied `displacement_t` (or
  `block_coefficient`) now sets the mass ahead of any hull record.
