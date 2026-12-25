- signal_processing.signal_analysis.fatigue (#6143): `SNCurve("basquin")` puts
  the alternating stress (half the range) into Basquin's law, as
  `FatigueDamageCalculator` does since #6072. Allowable cycles rise by
  2^(-1/b) (1,024 at b = -0.1), and `get_stress_range` returns the range,
  twice the former amplitude.
