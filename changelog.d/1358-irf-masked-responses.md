- motion_forecast.irf (#1358, after-merge read of #8139) rejects masked
  responses at integration and component frequencies, including through
  the analytic and grid adapters. Frequency diagnostics give the limits
  for the sampled half-window `T = round(tau_max / dt) * dt`.
