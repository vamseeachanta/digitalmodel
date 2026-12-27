- geotechnical.pile_axial_cpt (#7316): `boulanger_dejong_filtered_qc` filters a
  qc profile at a tip by the Boulanger and DeJong (2018) model, Eqs. (3)-(8),
  and `unified_axial_capacity(..., qp_method="filtered")` uses it for qp, as
  Lehane et al. (2020) define qp for layered sand. The default stays the mean
  qc within 1.5 D of the tip.
