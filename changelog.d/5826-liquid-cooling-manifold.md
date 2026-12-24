- thermal.liquid_cooling (#5826, second slice): `branch_resistance` gives the
  Darcy-Weisbach branch resistance (h = r Q^2) for a stated friction factor and
  minor-loss sum; `parallel_branch_split` splits a loop flow between parallel
  branches with one shared head loss and reports the max/min imbalance ratio and
  the largest deviation from the mean; `pump_power` gives hydraulic and shaft
  power. NaN, zero or negative resistance, an empty branch list and efficiency
  above 1 are refused.
