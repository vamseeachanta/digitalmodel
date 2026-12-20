- docs (#5416): the worked examples of 56 documents were run on main. Three documents
  differed. `docs/domains/structural/STRUCTURAL_ANALYSIS_IMPLEMENTATION.md` stated PASS for its
  column and plate use cases; main gives FAIL (utilisation 6.041 and 1.389, against 0.697 and
  0.548 stated), and the document's own formulas agree with main. The catenary port summary now
  states S = sqrt(d(2F/w - d)) and examples that pass the F > w·d check, and the hanging-monopile
  check table reads 0.14 % instead of 0.15 %. `tests/docs/test_worked_examples_nightly.py`
  repeats the comparison in the nightly run (marker `slow`); the register is
  `docs/audits/worked-examples-2026-12-20.md`.
