- subsea.on_bottom_stability.stability_cases (#7297): `catalogue_pipe_sections`
  passes the given `nps` to the line-pipe catalogue unchanged, so a boolean or
  text NPS raises TypeError instead of `True` finding NPS 1.
