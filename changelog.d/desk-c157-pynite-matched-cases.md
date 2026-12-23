- structural (pilot P15, #4180): PyNite matched cases in
  `tests/structural/test_pynite_matched_cases.py` (skipped without PyNiteFEA)
  and `docs/oss-landscape/pynite-matched-cases-p15.md`. 24 of 25 cases agree
  with digitalmodel and the closed forms; PyNite returns wrong values for NumPy
  `int32` inputs. Recommendation: adopt PyNite for inclined-member frames and
  trusses only, after the numpy 2 migration (every PyNiteFEA release requires
  `numpy>=2.4`).
