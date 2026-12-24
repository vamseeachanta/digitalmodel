- asset_integrity.corroded_pipe (#6406): `b31g_original` and `modified_b31g`
  return a failure pressure of 0 for a through-wall defect (d = t), where the
  area idealisation had kept a positive value. With an MAOP the result is now
  `acceptable=False`. Partial depths (d < t) are unchanged.
