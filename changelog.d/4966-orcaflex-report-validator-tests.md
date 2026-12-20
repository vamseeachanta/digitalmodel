- solvers.orcaflex: value tests for `extract_geometry`, `extract_dynamic_results`, the Level 2
  validator helper methods, `OrcaFlexModelGenerator.validate` and `read_compound_table` (#4966).
  A NaN static coordinate or a line with no nodes now raises `ValueError` in `extract_geometry`
  (a leading NaN hid the lowest node). Dynamic tension and bend-moment envelopes are placed on the
  range graph's own arc-length axis; a count mismatch or a NaN value raises `ValueError` (a NaN
  maximum was taken as the governing point). The Level 2 analysis mode is the model's
  `DynamicsSolutionMethod` (every model was labelled "Time Domain (Dynamic)"). The model generator
  marks as invalid an empty or non-mapping `Line`, a NaN, infinite or negative Hs, and a stated
  vessel or line property that is not a finite positive number (an empty CSV cell passed).
