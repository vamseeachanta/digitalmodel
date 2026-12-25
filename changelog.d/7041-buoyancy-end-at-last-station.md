- riser_fatigue.buoyancy_screening (#7041 after-merge read): a module layout
  that ends exactly at the last sampled station is accepted again. The end
  check uses `within_limit`, and `module_starts_m` / `end_m` are exact sums
  rounded once (as `math.fsum`), so they no longer drift by ulps; they move by
  at most 1.5e-15 relative. `CandidateResponse` checks its stations and
  touchdown interval with `validate.non_negative_values`, stores them as
  float tuples, and refuses a non-`BuoyancyLayout` layout and non-response
  excursions or spectra.
