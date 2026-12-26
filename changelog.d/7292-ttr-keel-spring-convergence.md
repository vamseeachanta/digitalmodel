- subsea.riser.ttr_keel_spring (#7292): `solve_ttr_keel_spring` solves the full-length
  TTR on a linear spring keel guide, as the modular bridge writes it, in Python. With a
  hinged keel joint the guide force tends to the rigid screen's contact force as the
  stiffness grows (error first order in 1/K, 1.8e-6 at 1e12 N/m for the synthetic case);
  a line continuous through the keel tends instead to a continuous beam over a rigid
  support, with a keel moment the rigid screen does not carry (-20,377 N·m, guide force
  +1.31 %, checked against a two-span `solve_bvp`).
