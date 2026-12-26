- drilling_riser.tool_passage (#7102): `minimum_riser_id_required` and
  `spacing_requirement_m` raise ValueError when finite inputs overflow the
  float range, instead of returning inf, and all three functions return
  Python floats. The drilling_riser module report adds revision E,
  `tool_passage` worked by hand with synthetic inputs.
