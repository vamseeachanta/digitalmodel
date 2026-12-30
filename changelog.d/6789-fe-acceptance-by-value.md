- structural.fe acceptance (#6789): `assess_stresses` judges FE stresses (MPa)
  against a criteria table given as input (quantity, limit, comparator, standard,
  clause, edition, mesh-size range) and reports utilisation |value| / limit per
  row. A mesh size or quantity with no row is NOT_EVALUATED; NaN, None, booleans,
  a unit other than MPa, an empty table and overlapping rows are refused. A
  singular peak leaves the check only through an `Exclusion` with a written
  reason, listed in the output. `mesh_convergence` flags `refine` when the
  governing non-excluded stress changes more than 2% over the two finest meshes
  and reports the grid convergence index (Fs 1.25) from three levels.
