- structural.flange_analysis.factors (#8476): `flange_factors(K)` raises ValueError
  naming K for K <= 1, NaN, infinity, booleans and integers too large for a
  float, where it returned wrong factors, ZeroDivisionError or a math domain
  error. Results for finite K > 1 are unchanged.
