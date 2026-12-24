- geotechnical.mudmat (#6300): the drained cohesion depth factor is now
  Brinch Hansen's dc = 1 + 0.4 k for every friction angle, the same as at
  phi' = 0, so a vertically loaded drained mudmat with c' > 0 no longer loses
  capacity between phi' = 0 and 0.1 deg. Only the c' term changes; c' = 0 and
  undrained results are unchanged. The drained mudmat sensitivity table and plot
  are regenerated (baseline 13240.0 -> 13302.5 kN).
