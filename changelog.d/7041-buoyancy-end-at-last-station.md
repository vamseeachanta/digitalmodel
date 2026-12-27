- riser_fatigue.buoyancy_screening (#7041 after-merge read): a module layout
  that ends exactly at the last sampled station is accepted again. The end
  check uses `within_limit`, and `module_starts_m` / `end_m` are exact sums
  rounded once (as `math.fsum`), so they no longer drift by ulps. For n
  modules the old running sum made 2n - 1 roundings, so positions move by at
  most 2n x 1.12e-16 relative (2.2e-15 at 10 modules, 2.2e-14 at 100), for
  example end 9.000000000000002 -> 9.0 for two modules and 738.8000000000085
  -> 738.8 (1.15e-14) for 100. Spectrum stations are matched to the stations
  as floats, both when the response is built and when spectral damage is
  computed, so a `Decimal('0.1')` or `Fraction(1, 10)` station still matches
  and its damage is evaluated. `StressSpectrum` checks its station with
  `validate.non_negative` and stores it as a float, so a boolean, time value,
  text, masked value or None is refused with ValueError. `CandidateResponse` checks its stations and
  touchdown interval with `validate.non_negative_values`, stores them as
  float tuples, and refuses a non-`BuoyancyLayout` layout and non-response
  excursions or spectra.
