- current_loads (#5198): the DNV-RP-C205 (2010) steady-flow drag entries (smooth 0.65,
  rough 1.05, transition) now cite Sec. 6.7.1.5, p. 56, instead of Sec. 6.7.2, and are
  `confirmed` from the repository's wind-register read of the public 2010 copy. A new
  confirmed entry holds the Re > 1e6 range. `reference_spread()` warns with
  `PostCriticalReynoldsWarning` when Re is not above it (the reference case is at
  8.4e5). The roughness entry cites Table 6-1; its marine growth values and the other
  14 entries remain `to verify` (15 of the original 18).
