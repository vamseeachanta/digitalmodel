- subsea.riser.ttr_cases (#7292): `to_modular_spec(..., keel_guide=...)` writes the
  keel guide of a spar as four horizontal linear spring/damper links, from the host at
  the keel elevation to the riser node at arc length `L - z_k`, with the caller's
  lateral stiffness in each direction at the centre. The linear links have zero
  preload in the centred, level reference geometry. Friction, hull pitch and the
  keel-joint taper are omitted.
