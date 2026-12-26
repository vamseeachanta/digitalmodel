- geotechnical (#5935, follow-up to #5941): `cpt_from_ags4_tables` now refuses
  duplicate SCPG parent records, a missing SCPG_TESN heading in SCPT or SCPG, an
  SCPT test with no SCPG parent (even when `area_ratio` is given), a missing SCPG
  group (SCPG is SCPT's parent group, AGS 4.1.1 Rule 10c), conflicting UNIT rows
  in one group, and an SCPG_CAR unit other than blank. Blank, None, pandas NA and
  numeric NaN test keys (including NumPy float32, Decimal NaN and zero-dimensional
  NumPy arrays holding NaN) and masked NumPy entries match each other and never
  the literal text "nan" or "NaN"; a masked entry's hidden value is never read.
  A NumPy float, as a selector or a table cell, keeps its own text (float32 0.1
  is "0.1"), and nullable Int64 key columns keep integer keys. A
  `test_id` that is not one text or number identifier (a list, tuple, set,
  bytes, bool, array with dimensions, or NumPy date or duration) is refused. A
  NumPy date or duration in a numeric cell is refused, a group that repeats a
  heading is refused, and pandas NA in SCPT_PWP2 or SCPG_CAR is a missing value.
  `read_ags4_cpt` asks python-ags4 not to rename repeated headings, so a file
  that repeats SCPG_CAR (or any SCPG or SCPT heading) is refused as well.
  No published number changes.
