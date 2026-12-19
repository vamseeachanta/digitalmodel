- subsea.viv_analysis (#5287): `VIVScreening` screens cross-flow lock-in from a
  reduced velocity of 3 to 16 by default, the DNV-RP-C205 (October 2010) Sec. 9.1.7
  band for low mass ratios (risers, pipelines); it was 4 to 8. The 4 to 8 band for
  wind exposed structures is `LOCK_IN_RANGES['cross_flow_high_mass_ratio']`. The
  cross-flow and in-line bands of `subsea.viv_analysis`, `orcaflex.viv_screening` and
  `viv_screening.workflow` now come from one module, `digitalmodel.viv_lock_in_bands`.
  The VIV explorer page is regenerated: 39 of its 75 points lock in, against 16 before.
