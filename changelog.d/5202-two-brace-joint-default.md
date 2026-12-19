- structural.jacket_topside.joint_strength_uc (#5202): a two-brace joint without
  `classification` takes the lowest axial capacity of K, T/Y and X (T/Y and X
  for braces on opposite faces), and the result says so. It was taken as K with
  balanced loads, 1.21 times the API RP 2A-WSD (2007) Sec. 4.2.4 T/Y capacity
  and 1.69 times the X capacity on the issue case. Stated load fractions and
  single-brace joints give the same capacity as before.
