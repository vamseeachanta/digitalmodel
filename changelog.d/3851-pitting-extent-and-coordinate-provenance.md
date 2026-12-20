- asset_integrity.assessment (#3851): the pitting equivalent LTA passes the
  characterized pit-field extent to `Level2Engine` through a new keyword-only
  `flaw_length_in`, so a custom population threshold no longer shortens the
  flaw (synthetic 4-row case: 40 in, was 10 in). Generated row labels
  (`GridParser.from_numpy`, `from_csv` without an index column, YAML lists, a
  default `RangeIndex(0, n, 1)`) now record `assumed_unit_spacing` and raise
  `pitting.row_spacing_assumed` instead of being reported as `index` pitch.
