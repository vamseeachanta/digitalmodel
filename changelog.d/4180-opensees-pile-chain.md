- solvers.opensees.solve_lateral_pile (#4180): free-head pile on linear
  Winkler springs in OpenSeesPy 3.7.1.2 (optional extra `opensees`). At 400
  elements it matches the semi-infinite beam closed form (attributed to
  Hetenyi 1946; citation assumed, not confirmed) within 0.1 % and the
  Matlock-Reese (1960) long-pile head coefficients (table values assumed,
  paper not read) within 1 %. Models with EI / (k_mean h^4) above 1e11 are
  refused before the solve (for uniform k, beta L < 1.25743e-3 n_elements).
  Refinement checks force and moment balance before returning the solution.
  For the 95 % free-length test, the head displacement agrees with a
  60-digit solve of the same model to within 1e-12 relative error.
  Unresolved solutions raise RuntimeError.
