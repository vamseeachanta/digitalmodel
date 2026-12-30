- HTML vessel tables infer decimal separators independently for each recognized
  measurement column. A draft of `9,750` alongside `12,5` saves as 9.75 m.
  Grouped tonnages keep their thousands and notes keep identifiers such as
  `Blocks 1,2 and 3`. Unresolved references such as `[1,2] 900 m` stop CSV
  export before they can change other rows. In cells with commas, only the
  first number may contain commas. A second number needs a marked footnote
  or a bracketed annotation after a unit, as in `1,500 m (1.5 km)`. All
  accepted numbers count when checking for conflicting separators. Units
  such as `(ft)` survive conversion. After pandas removes hidden content,
  the scraper separates footnote digits in both `td` and `th` cells.
  Ambiguous digit splits and conflicting separators stop export.
