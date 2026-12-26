- well.drilling.cementing (#3831): `PrimaryCementing.placement_pressures` gives the
  static annulus pressure at the shoe against a supplied fracture gradient, and the
  static U-tube differential across the top plug on the float collar, balanced at
  the shoe (annulus pressure at the shoe less the shoe-track slurry head, minus the
  casing pressure above the plug), for a vertical well at the end of displacement
  (12/231 psi per lb/gal per ft; friction excluded). The external annulus pressure
  at collar depth is a separate output. It is an ideal static balance, not the
  pressure trapped after the float valve closes.
