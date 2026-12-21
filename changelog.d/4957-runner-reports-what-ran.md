- orcaflex universal runner (#4957): `simulation_time` sets the main stage, not the build-up
  stage, and is refused for a model without exactly two stages; without it the model runs its
  own stages instead of 100 s. `analysis_type` and the other settings in a configuration file
  are used. Models that would write the same `.sim` are failed, and the saved report lists
  excluded files. `run_static_analysis` applies and reads back the tolerance and iteration
  limit. The placeholder iterative workflow raises. The data server returns only a file that
  matches the whole request.
