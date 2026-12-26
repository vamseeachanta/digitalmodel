- geotechnical.pipe_embedment (#7322, follow-up to #7510):
  `static_embedment_method1` no longer refuses a weight whose root lies where
  rho B / su0 <= 10 when a shallower probe point has rho B / su0 > 10. The
  search uses F at min(x, 10) and refuses only if x > 10 at the root, or if Qv
  with an assumed upper bound F = 1.847 could reach the weight in the x > 10
  stretch. Example: D 0.5 m, W 2.0 kN/m, su 0.05 + 3.0 z kPa, gamma' 6 kN/m3
  now gives 0.2329 m (groundhog 0.15.0: 0.2329 m) instead of a refusal. Roots
  main already returned are unchanged. Method 1 inputs are checked with
  `digitalmodel.common.validate`, so NumPy booleans, one-element arrays and
  numeric text are refused.
