- naval architecture (#4979, NA-03, NA-09, NA-13, NB-08): the loading computer
  refuses a weight item that lies outside the hull; such weight was dropped from
  the load curve, so a failing bending moment could pass. The combined
  still-water and wave envelope refuses a wave moment outside the 90-500 m rule
  length range. `evaluate_damage_case` refuses a negative heel. The propeller
  model refuses quadrants 2 to 4 without Fourier data unless
  `allow_unsourced_estimate=True`.
