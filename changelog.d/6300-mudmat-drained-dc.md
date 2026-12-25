- geotechnical.mudmat (#6300): the drained cohesion depth factor is now
  dc = 1 + 0.4 k for every friction angle, the same as at phi' = 0, so dc no
  longer steps down just above phi' = 0. The source is assumed: the form is
  attributed to Brinch Hansen (1970) but has not been checked against the
  bulletin. For a vertically loaded drained mudmat with c' > 0, capacity at
  phi' = 0.1 deg is now above the phi' = 0 value (issue row 4: 6098.075 kN
  against 6081.982 kN, +0.265 %). A smaller drop remains just above phi' = 0
  from the shape factor sc, which #6300 keeps open (row 4: -0.242 % at
  1e-6 deg, -0.192 % at 0.01 deg; back to the phi' = 0 value at 0.048 deg).
  Only the c' term changes; c' = 0 and undrained results are unchanged. The
  drained mudmat sensitivity table and plot are regenerated (baseline 13240.0
  -> 13302.5 kN), and the benchmark case mudmat-drained-embedded-cohesion moves
  to dc 1.2, q 1446.210 kPa, V 52063.58 kN.
  The mudmat lookup tables (P14 module 10) are rebuilt: 1,539 invariant
  breaks instead of 1,599, of which 756 (was 816) are at phi' = 0 in
  cphi_loads, largest drop 15.1 % (was 15.4 %); hand cell H5 is 20,917.07 kN
  (was 20,872.99). The recorded Deckhand cells predate #6300, so the two with
  drained c' > 0 are skipped, and the three drained c' = 0 cells with D < B'
  are compared without dc (dc is not compared there; the fourth, sand B 10,
  D 20, is already skipped for D > B'): 10 of 14 cells are compared, 7 of
  them with all eleven factors.
