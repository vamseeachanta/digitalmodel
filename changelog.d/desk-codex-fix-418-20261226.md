- HTML vessel tables now use one decimal convention per column. A draft of
  `9,750` alongside `12,5` is saved as 9.75 m, while grouped tonnages retain
  their separate thousands convention. The convention is taken from the first
  number in each cell, the one the vessel writer reads, even after a qualifier
  such as `up to`. Only that number is rewritten, so units such as `(ft)` reach
  the writer unchanged. Superscripts are bracketed before pandas flattens the
  table, so a footnote `1,500<sup>1</sup>` is read as 1,500. If measurements in
  one column mix decimal conventions, extraction stops before CSV export.
