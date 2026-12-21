- subsea.pipeline.free_span (#5245): the added mass near the seabed follows DNV-RP-F105 (February 2006)
  Sec. 6.9.1, C_a = 0.68 + 1.6 / (1 + 5 e/D) for e/D < 0.8, in place of a straight line from 1.5 to 1.0.
  For a pipe touching the seabed the coefficient goes from 1.50 to 2.28, and the allowable span of a
  10.75 inch pipe at 0.5 m/s from 14.34 m to 13.55 m. From e/D of about 0.31 to 0.8 the span is slightly longer
  (at most 0.5 % for that pipe).
