- solvers.orcaflex: value tests for the pretension and fender verdicts, the Level 2 validator
  status, natural-period range checks, the line-length update, natural periods from stiffness,
  receptance and the wave helpers (#4966). A missing, zero or non-finite tension, fender force,
  target or tolerance, or an empty table, now raises `ValueError` in `Mooring.get_tension_criteria`
  and `Mooring.get_fender_criteria` instead of passing (a NaN tension gave a pass; a NaN fender
  force was dropped from the sum). `calculate_frequency_response` reports `inf` where
  K - omega^2 M is singular, before an invented 1e6. `get_wave_peak_enhancement_factor_by_region`
  refuses an unknown region (before 0, below the JONSWAP minimum of 1) and a non-finite or
  non-positive Tp (before a NaN Tp gave 8).
