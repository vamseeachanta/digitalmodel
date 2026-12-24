- thermal.liquid_cooling (#5826, first slice): `coolant_flow` gives the mass and
  volume flow that carry a heat load at a stated supply and return temperature,
  with fluid properties as inputs; `log_mean_temperature_difference` and
  `cdu_exchanger` give the counterflow or parallel-flow LMTD, the required UA and
  the approach for a CDU exchanger. Zero or negative terminal temperature
  differences, NaN and a crossflow arrangement are refused; a counterflow
  temperature cross with both terminal differences positive is screened.
