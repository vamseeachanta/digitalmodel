- `naval_architecture.semisub_stability`: a trimmed intact condition (G off the column centre)
  now takes GM at the solved waterplane, I / V + n . (B - G), instead of the level-trim
  KB - KG (#5489). The old value was n . (B - G) cos(trim) and lay above the solved GM when
  B is below G, overstating it by |n . (B - G)| (1 - cos trim). For the example ring semi
  with no tanks, KG 18 m and G 1.5 m forward (13.3 deg trim by the head), the transverse GM is
  6.513 m, before 6.822 m. A note states the trim. Level-trim results are unchanged.
