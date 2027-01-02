- geotechnical.pipe_embedment (#7322): `static_embedment_method1` adds the
  DNV-RP-F114 undrained method 1 embedment (bearing capacity with a strength
  gradient, depth factor and buoyancy). groundhog 0.15.0 cites DNV-RP-F114
  for the method and interpolates F on two arrays whose origin it does not
  state; that they come from a DNV-RP-F114 figure is assumed. Here F is the closed-form fit of Davis and Booker (1973) that
  groundhog attributes to API RP 2GEO (2011), assumed, not read from the
  standards. The fit lies within 1.6 % of groundhog 0.15.0's F arrays
  over rho B / su0 in [0, 10]. Clause locators not established.
  Worked case: D 0.5 m, W 2.0 kN/m, su 1.0 + 1.5 z kPa, gamma' 6 kN/m3 give
  0.063 m (groundhog with its F arrays: 0.063 m, 0.27 % apart); method 2
  gives 0.057 m for the same inputs.
