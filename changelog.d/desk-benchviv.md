- benchmarks/viv: scored benchmark of 99 cases for VIV and riser dynamics
  (Strouhal and shedding frequency, reduced velocity and lock-in screens,
  beam, string and tensioned-beam natural frequencies including WKB, the
  DNV-RP-F105 (2006) in-line response model, wind vortex shedding of
  tubulars, added mass), each with an independent expected value and source.
  90 pass. The 9 recorded gaps are tracked in #6233 to #6238 (NumPy integer
  inputs refused, NaN inputs returned as values or as "no lock-in").
