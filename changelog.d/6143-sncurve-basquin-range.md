- signal_processing.signal_analysis.fatigue (#6143): `SNCurve` with
  `curve_type="basquin"` puts the alternating stress (half the range) into
  Basquin's law, and `get_stress_range` returns the range (twice the
  amplitude). Allowable cycles rise by 2^(-1/b) (1,024 at b = -0.1); the
  inverse range doubles. The formula agrees with `FatigueDamageCalculator`
  after #6072 before its one-cycle minimum. At a 2,000 MPa range with
  σ_f = 1,000 MPa and b = −0.1, the curve gives 0.5 cycles and the damage
  calculator uses 1 cycle.
