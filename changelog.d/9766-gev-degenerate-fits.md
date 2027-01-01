- hydrodynamics.extreme_value.fit_gev (#9766): refuses a fit whose shape lies on
  the lower-endpoint likelihood ridge, xi > (n - k) / k with k values equal to the
  minimum (tied minima, for example rounded values); `GEVFit.warnings` reports a
  fitted shape xi >= 1 (infinite mean, also the signature of near-tied minima) and
  xi <= -1 (density not vanishing at the upper endpoint). Derivation in the module
  docstring.
