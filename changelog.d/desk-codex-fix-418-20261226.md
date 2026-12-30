- HTML vessel tables infer decimal separators independently for each recognized
  measurement column. A draft of `9,750` alongside `12,5` saves as 9.75 m.
  Grouped tonnages keep their thousands and notes keep identifiers such as
  `Blocks 1,2 and 3`. Every number in a measurement cell is separator
  evidence, so a second measurement such as `(4,921.26 feet)` cannot hide a
  conflict. A cell with two comma numbers, or with a number before its comma
  number such as `[1] 1,500 m`, stops export. Units such as `(ft)` are kept. After pandas removes hidden content, the
  scraper separates superscript and linked footnote digits from measurements
  in both `td` and `th` cells. Ambiguous splits between digits and conflicting
  separators stop CSV export.
