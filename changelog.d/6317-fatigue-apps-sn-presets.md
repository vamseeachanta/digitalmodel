- The `API_WJ_in_air` and `Eurocode3_80` S-N presets in structural.fatigue_apps
  use both segments and the knee from the catalogue (#6317). Rounded intercepts
  give about 9,923,541 cycles just below the API WJ knee and 10,000,000 at the
  knee, a 0.76% difference. API WJ has no fatigue limit. EC3 category 80 has
  its cut-off at 1e8 cycles (32.37 MPa).
