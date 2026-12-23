- geotechnical (#5935, follow-up to #5941): `cpt_from_ags4_tables` now refuses
  duplicate SCPG parent records, a missing SCPG_TESN heading in SCPT or SCPG, an
  SCPT test with no SCPG parent (even when `area_ratio` is given), a missing SCPG
  group (SCPG is SCPT's parent group, AGS 4.1.1 Rule 10c), conflicting UNIT rows
  in one group, and an SCPG_CAR unit other than blank. Blank, None, pandas NA and
  numeric NaN test keys (including NumPy float32) match each other and never the
  literal text "nan". No published number changes.
