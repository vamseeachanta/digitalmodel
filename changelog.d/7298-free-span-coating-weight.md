- subsea.pipeline.free_span.span_cases (#7298): pipes may carry coating and
  concrete layers (name, thickness, density; caller inputs). Cases record them
  with the coated outer diameter, and `submerged_weight_n_per_m` adds each
  layer and displaces water to the coated diameter. Frequencies and onset
  screens still use the bare pipe; that gap is named in each coated result.
