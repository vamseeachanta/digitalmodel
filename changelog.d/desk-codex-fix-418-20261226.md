- HTML vessel tables infer decimal separators independently for each recognized
  measurement column. A draft of `9,750` alongside `12,5` saves as 9.75 m.
  Grouped tonnages keep their thousands and notes keep identifiers such as
  `Blocks 1,2 and 3`. The scraper reads the first number after any qualifier
  and keeps units such as `(ft)`. Superscripts, inline superscript styles and
  footnote links keep their digits separate from the measurement. Ambiguous
  splits between digits and conflicting separators stop CSV export.
