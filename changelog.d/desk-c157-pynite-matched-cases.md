- structural (pilot P15, #4180): PyNite matched cases in
  `tests/structural/test_pynite_matched_cases.py` (skipped without PyNiteFEA), its PyNite-free int32 arithmetic in
  `tests/structural/test_pynite_int32_arithmetic.py`
  and `docs/oss-landscape/pynite-matched-cases-p15.md`. 24 of 25 cases agree
  with digitalmodel and the closed forms, each with the same input in both
  codes for the quantities compared; PyNite returns wrong deflections when E, Iz, length and load are
  NumPy `int32` (E·Iz overflows). Recommendation: adopt PyNite for
  inclined-member frames and trusses only, after the numpy 2 migration
  (the tested PyNiteFEA 3.3.0 requires `numpy>=2.4.0`; digitalmodel pins
  `numpy<2`).
