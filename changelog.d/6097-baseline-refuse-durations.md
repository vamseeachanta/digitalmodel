- seismic.baseline (#6097 follow-up): `pre_event_mean(samples=...)` and
  `polynomial_detrend(order=...)` raise ValueError for `np.timedelta64`
  durations, which NumPy registers as integers; a duration is not a count.
