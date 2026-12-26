- geotechnical.mudmat_torsion (#7319): `horizontal_torsion_sliding` gives the undrained
  sliding capacity of a rectangular base under a horizontal load and torsion, from the
  Dunne (2016) interface solution in closed form. `mudmat_vhm.evaluate_case` reports
  torsion_sliding_utilisation for an undrained load case with `torsion_knm` and refuses
  it for a drained one.
