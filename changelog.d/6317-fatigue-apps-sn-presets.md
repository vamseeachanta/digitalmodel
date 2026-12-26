- structural.fatigue_apps (#6317): the `API_WJ_in_air` and `Eurocode3_80`
  S-N presets take both segments and the knee from the S-N catalogue, so the
  segments meet at the knee; API WJ has no fatigue limit and EC3 category 80
  has its cut-off at 1e8 cycles (32.37 MPa).
