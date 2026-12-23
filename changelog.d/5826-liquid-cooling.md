- thermal.liquid_cooling (#5826, first slice): `coolant_flow` gives the mass and
  volume flow that carry a heat load at a stated supply and return temperature,
  with fluid properties as inputs; `log_mean_temperature_difference` and
  `cdu_exchanger` give the counterflow or parallel-flow LMTD, the required UA and
  the approach for a CDU exchanger. A temperature cross, NaN or a crossflow
  arrangement is refused.
