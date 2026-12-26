- geotechnical.mudmat_vhm (#7338 follow-up): `evaluate_case` gives sliding utilisation 0
  for a load with no horizontal component, also on a base with no sliding resistance
  (it gave inf and failed the case). When the horizontal load exceeds the sliding
  resistance, governing is "sliding" and the bearing utilisation is nan with a note (it
  was inf with governing "bearing"). The factored check follows the same rules.
