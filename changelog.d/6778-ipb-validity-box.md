- fatigue.scf_library (#6778): `efthymiou_ty_ipb` enforces the Efthymiou
  validity box and raises ValueError naming the input for NaN, infinite or
  out-of-range geometry; a non-real value assigned to the geometry after
  construction raises TypeError in both `efthymiou_ty_ipb` and
  `efthymiou_ty_axial`. Finite in-box results are unchanged.
