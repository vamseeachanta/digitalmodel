- signal_processing.signal_analysis.fatigue (#6072): `FatigueDamageCalculator`
  with a `basquin` S-N curve puts the alternating stress (half the range) into
  Basquin's law. Unclamped allowable life rises by 2^(-1/b) (1,024 at b = -0.1)
  and linear Miner damage falls by the same factor.
