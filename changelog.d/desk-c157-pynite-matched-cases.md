- structural (pilot P15, #4180): PyNite matched cases in
  `tests/structural/test_pynite_matched_cases.py` (skipped without PyNiteFEA), its PyNite-free int32 arithmetic in
  `tests/structural/test_pynite_int32_arithmetic.py`
  and `docs/oss-landscape/pynite-matched-cases-p15.md`. 24 of 25 cases agree
  within the stated tolerances. Direct PyNiteFEA 2.0.2 and 3.3.0 calls
  give incorrect cantilever deflections when NumPy `int32` products
  overflow. The optional 2.0.2 frame adapter converts inputs to float.
