- lift assembly surface (#7305): `assembly_lumped_hydrodynamics` takes an
  optional `surface_slope` (d eta/dx, d eta/dy) and then measures each lumped
  part's depth normal to the tangent plane of the surface above its centre of
  volume, with the centre of wetted volume on the downward normal, after the
  Orcina lumped-buoy cylinder model. `airy_surface_slope` gives the gradient
  of a linear regular wave. Block B of F01 under eta = 0.1 x with the parent
  0.5 m up: depth 0.666675 m against 0.67 m vertical. Without `surface_slope`
  results are unchanged.
