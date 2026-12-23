- process_piping.reverse_osmosis (#5826, third slice): `ro_stage` screens one
  RO stage: recovery, concentrate flow and concentration from the salt balance,
  ideal van 't Hoff osmotic pressure of feed, concentrate and permeate, mid-stage
  net driving pressure, exit driving pressure (``feasible`` is False when it is
  not positive), flux and specific flux. NaN, None, bool, text, recovery of 1,
  salt passage outside [0, 1] and temperatures below absolute zero are refused.
