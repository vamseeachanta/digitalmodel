- geotechnical (#5935, follow-up to #5941): `cpt_from_ags4_tables` now refuses
  duplicate SCPG parent records, a missing SCPG_TESN heading in SCPT or SCPG, an
  SCPT test with no SCPG parent (even when `area_ratio` is given), conflicting
  UNIT rows in one group, and an SCPG_CAR unit other than blank. Blank and NaN
  test keys match. No published number changes.
