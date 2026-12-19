- subsea.flexible_pipes.design_checks_17J (#5203): the survival and accidental
  load case uses 0.85, API Spec 17J (2008) Table 6, not 0.91. The old value
  allowed 1.07 times the code stress. 0.91 now belongs to the new `HYDROTEST`
  case only. **Breaking:** `edition` ("1996" or "2008") or `utilisation_factor`
  is required, since the 1996 table gives 0.55 in normal operation, not 0.67.
  `UTILISATION_FACTORS` is keyed by edition. The result names the edition and
  the Table 6 column, and lists checks not evaluated. An applied radius without
  a minimum bend radius is refused; it was passed at zero utilisation.
