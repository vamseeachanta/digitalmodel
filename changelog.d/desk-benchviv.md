- benchmarks/viv: scored benchmark of 99 cases for VIV and riser dynamics
  (Strouhal and shedding frequency, reduced velocity and lock-in screens,
  beam, string and tensioned-beam natural frequencies including WKB, the
  DNV-RP-F105 (2006) in-line response model, wind vortex shedding of
  tubulars, added mass), each with an independent expected value and source.
  All 99 pass after the fixes for #6233 to #6238. The 21 cases with assumed
  standard coefficients check the arithmetic only.
