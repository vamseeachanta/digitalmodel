- hydrodynamics rectangular H103 qualification (#2136): each axis record of
  `qualify_rectangular_h103` now gives `streamwise_ratio_bounds` (c/b, c/a),
  the streamwise ratio with the longest and shortest face side in place of
  sqrt(ab), and `drag_branch_sensitivity`, BRANCH_SENSITIVE when the legacy
  plate/prism branch differs across that range. Legacy coefficients are unchanged.
