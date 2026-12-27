- The buried pipe cover screen reports assumed rock uplift bounds for a uniform
  layer at 2 ≤ H/D ≤ 8 (inclusive, relative tolerance 1e-9) and rock particle sizes of 25–75 mm (DNV-RP-F110,
  October 2007, App. B.3.5, Table B-2 and the limits under it, p. 46). A layer's
  `particle_size_mm` outside 25–75 mm withholds the range; without it the
  grading is reported as an assumption. Download excludes shear. The screen
  rejects zero demand and flotation factors below 1.0, its own assumed floor
  (DNV-RP-F109, October 2010, Sec. 3.3 gives no factor) (#7717).
