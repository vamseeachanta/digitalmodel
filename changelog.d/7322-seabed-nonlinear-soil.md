- geotechnical.seabed_nonlinear_soil (#7322): the initial-penetration backbone
  of the Randolph and Quiggin (2009) non-linear seabed model, as given in the
  OrcaFlex help topic "Seabed nonlinear soil model theory": bearing factor
  Nc(z/D), ultimate resistance Pu = Nc su(z) D, and P(z) = zeta/(1 + zeta) Pu
  with zeta = z Kmax / D, plus a curve of P and the secant stiffness P/z.
  a, b and Kmax are caller-given (the help topic gives no defaults). Uplift,
  suction decay, repenetration and soil buoyancy are not implemented.
  Worked case: D 0.3 m, su 2.0 + 1.5 z kPa, a 6, b 0.25, Kmax 200 give
  P = 3.334 kN/m at z = 0.15 m.
