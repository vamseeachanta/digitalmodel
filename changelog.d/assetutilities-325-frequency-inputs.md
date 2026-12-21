- Natural-frequency functions refuse bad input instead of returning 0 or a frequency of something else
  (counterparts of assetutilities #325). `VIVTubularMembers.get_natural_frequencies` returned 0 Hz for a zero
  modulus or second moment of area, and the frequency of the added mass alone for a missing pipe weight;
  `HungRiser.natural_period_s` returned 0 s for zero length; `utube_natural_frequency` returned 0 rad/s for
  zero gravity; `tensioned_beam_periods`, `natural_frequency` and `taper_adjusted_natural_frequency` accepted
  missing mass or non-positive input. Both OrcaFlex RAO readers read a zero, negative or NaN period as the
  0 rad/s row. All now raise ValueError; an infinite RAO period is still 0 rad/s.
