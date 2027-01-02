- geotechnical.pipe_embedment (#7322, follow-up to #7510):
  `static_embedment_method1` no longer refuses a weight whose root lies where
  rho B / su0 <= 10 when a shallower probe point has rho B / su0 > 10. The
  search uses F at min(x, 10) and refuses only if x > 10 at the root, or if Qv
  with an assumed upper bound F = 1.847 could reach the weight in the x > 10
  stretch. Example: D 0.5 m, W 2.0 kN/m, su 0.05 + 3.0 z kPa, gamma' 6 kN/m3
  now gives 0.2329 m (groundhog 0.15.0: 0.2329 m) instead of a refusal. Some
  roots the earlier search returned are now refused as not established: it
  probed x at fixed points and could miss a narrow x > 10 stretch. Example:
  D 0.5 m, W 0.71 kN/m, su 0.1107 + 3 z kPa, gamma' 6 kN/m3 gave 0.0943 m;
  x > 10 for z in about (0.0866, 0.0933) m, where Qv with F = 1.847 reaches
  0.795 kN/m, so the crossing is not established there. Method 1 inputs are checked with
  `digitalmodel.common.validate`, so NumPy booleans, one-element arrays and
  numeric text are refused.
