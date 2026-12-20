- common.limits: the pass or fail verdicts that still compared with a plain `<=` now use
  `within_limit`, so a demand exactly at its limit passes in every module that
  `docs/audits/exact-limit-verdicts.md` lists. The list also names each comparison left plain
  or strict, with its reason. Utilisations and other calculated numbers do not change.
- Equality now passes where it failed before: the line utilisation with the safety factor in
  `orcaflex.mooring_design`, a fatigue life equal to the design life and a damage of exactly
  1.0, and the current margin in the older cathodic protection calculation.
- tests: a contract test reports a new plain-comparison verdict in the changed modules, and the
  atlas provenance check reads each git object once, which cuts its time to about a third.
