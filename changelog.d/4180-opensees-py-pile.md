- solvers.opensees.solve_py_pile (#4180): free-head pile on nonlinear p-y
  springs (`py_curves.Curve` backbones as OpenSees ElasticMultiLinear
  springs, constant tail, origin loading only). The solve runs in a fresh
  Python process, so an OpenSees model the caller has open is kept. On a 24 m
  pile in Matlock soft clay (assumed inputs) it agrees with the in-repository
  finite-difference p-y solver within 1e-3 of the head deflection; a linear
  backbone gives the linear chain's result within 1e-9. A published p-y
  worked example is still open.
