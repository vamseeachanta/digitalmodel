- uncertainty.study (#1427): `run_study` runs a YAML study end to end with
  percentiles, tornado, Spearman ranks and a screening share, plus
  `plot_tornado` and `plot_fan`; a primary or screening metric that is a prior
  name or missing on any row raises, and so does an evaluator output whose
  column is a sampled input.
