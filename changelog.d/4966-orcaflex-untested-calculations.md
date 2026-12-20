- orcaflex: the public calculations and pass/fail decisions listed in #4966 now have a hand-calculated
  test and a failing case. Corrected: the mooring stiffness anisotropy factor is now k_max/k_min and no
  longer depends on axis order or calls an unrestrained system isotropic; linked statistics record
  under `meta.basename` instead of failing with KeyError after the CSV is written; a line-group
  average with a missing member reads "not evaluated"; a non-finite support-spring tension is refused.
