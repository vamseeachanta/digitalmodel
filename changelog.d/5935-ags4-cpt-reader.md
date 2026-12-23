- geotechnical (#5935): `ags4_cpt.cpt_from_ags4_tables` turns AGS4 SCPG/SCPT
  tables into `CPTData` (depth, qc, fs, u2), with units read from the UNIT row
  and refused when blank or unknown. The cone area ratio comes from SCPG_CAR or
  the caller, never a default. `read_ags4_cpt` reads a file through the optional
  python-ags4 package (LGPL-3.0, not vendored). No published number changes.
