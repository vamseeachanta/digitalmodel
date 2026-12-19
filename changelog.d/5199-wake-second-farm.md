- wind_energy (#5199): both wake models are checked against Lillgrund, a farm
  not used for tuning (`wind_energy.wake_validation`, measured row power from
  the PyWake 2.6.5 validation data). With the constants tuned to Horns Rev 1
  unchanged, the RMS error of the row power ratio is 0.132 for the Gaussian
  model and 0.094 for Jensen, against 0.036 and 0.052 at Horns Rev 1. No
  direction spread from 0 to 10 deg brings it below 0.131 and 0.090. The
  reference case and its stored results are unchanged.
