- tests/fatigue (P15): fatpack matched cases for rainflow counting, DNV-RP-C203
  (2011) endurances and Miner sums, skipped when fatpack is absent; report in
  `docs/oss-landscape/fatpack-matched-cases.md` (45 of 64 agree: counting 9,
  pathological 6, S-N 28 of 42, Miner 2; keep the in-house code). Hand
  references from an independent three-point count. No engineering number
  changes; defects filed as #5965 and #5966 (#5966 since fixed by #6086;
  the `pypi_rainflow` registry adapter still accepts NaN, strict xfail).
