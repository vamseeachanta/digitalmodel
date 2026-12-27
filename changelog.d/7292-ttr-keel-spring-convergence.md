- subsea.riser.ttr_keel_spring (#7292): `solve_ttr_keel_spring` solves the full-length
  TTR on a spring keel guide in Python. With zero clearance and a free hinge, the
  guide force approaches the rigid screen's contact force as stiffness grows.
  With zero clearance a line continuous through the keel approaches a beam over a rigid
  support, with a keel moment the rigid screen does not carry (-20,377 N·m, guide force
  +1.31 %, checked against a two-span `solve_bvp`).
