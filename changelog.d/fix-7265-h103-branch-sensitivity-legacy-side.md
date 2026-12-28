- hydrodynamics rectangular H103 qualification (follow-up to #7265):
  `drag_branch_sensitivity` is now BRANCH_STABLE only when both
  `streamwise_ratio_bounds` sit on the side of the reported `drag_branch`.
  A legacy ratio just under unity (plate) with a bound on unity (prism) was
  wrongly reported stable; it is now BRANCH_SENSITIVE. Legacy coefficients,
  ratios and bounds are unchanged.
