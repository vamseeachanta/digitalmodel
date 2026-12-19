- marine_ops.installation.jtube_pull_in (#5309): closed-form quasi-static J-tube
  pull-in screen. `jtube_pull_in` splits the top tension into back tension,
  submerged weight, straight sliding friction and bend friction, and reports
  bend contact force per length and product curvature and bending stress;
  `check_bending` compares the stress with a caller-supplied allowable.
  Friction, back tension, clearance and allowable carry a stated basis and have
  no default. `examples/domains/installation/jtube_pull_in_d04.py` runs it on
  the D04 model geometry; the licensed D04 comparison is NOT EVALUATED.
