- HTML vessel tables now use one decimal convention per column. A draft of
  `9,750` alongside `12,5` is saved as 9.75 m, while grouped tonnages retain
  their separate thousands convention. If measurements in one column mix
  decimal conventions, extraction stops before CSV export, including when
  units, footnotes or qualifiers follow the conflicting value.
