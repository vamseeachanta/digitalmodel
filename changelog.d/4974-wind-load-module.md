- wind (#4974): review fixes. The Froya-type inverse stays on the rising branch of
  `U(U0)` when the target period exceeds `t_ref`, and raises when the speed exceeds the
  model's maximum. The DNV-RP-C205 Scruton exemption (`Ks >= 15`, 9.5.4.8) applies only
  when the Reynolds number at onset is at least 5e5; below that no exemption is taken.

- wind (#4974, phase 3): spread study. Every code basis of the four benchmark
  structures runs with every averaging-period model (51 runs), each force split into
  averaging conversion, profile, density, gust factor, shape coefficient, dynamic
  factor and shielding (`docs/domains/wind/spread-study.md`). New 1 m² lookup table
  by code and stated averaging period, onshore and offshore, for checking design
  answers (`docs/domains/wind/verification-lookup.md` and CSV).

- wind (#4974): four benchmark structures (steel stack, pipe-rack bay, moored ship,
  jacket topsides) run through EN 1991-1-4, ASCE 7-02, DNV-RP-C205, API RP 2A-WSD
  and UFC 4-159-03, with the force per basis and the step behind the spread
  (`docs/domains/wind/benchmark-structures.md`). The register of code values now
  holds numbers read from public copies. New: along-wind gust factors
  (EN Annex B, ASCE 6.5.8) and cross-wind response (EN Annex E).
