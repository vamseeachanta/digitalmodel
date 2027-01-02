- The EC3 tubular column check now uses curve `a0` for hot-finished S460
  at 440 MPa when the wall exceeds 16.000 mm and is at most 40.000 mm.
  Set `steel_grade` to `S460NH` or `S460NLH` to check the supplied yield
  against the product minimum in SCI P432. Automatic selection reports the
  grade assumption (#8880).
