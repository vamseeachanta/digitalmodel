- signal_processing.signal_analysis.fatigue (#6143): `SNCurve` with
  `curve_type="basquin"` puts the alternating stress (half the range) into
  Basquin's law, and `get_stress_range` returns the range (twice the
  amplitude). Allowable cycles rise by 2^(-1/b) (1,024 at b = -0.1); the
  inverse range doubles. Matches `FatigueDamageCalculator` after #6072.
