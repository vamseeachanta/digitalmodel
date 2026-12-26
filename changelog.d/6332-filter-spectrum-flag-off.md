- signal_processing.time_series (#6332): `TimeSeriesComponents.filter_spectrum`
  returns the spectrum unfiltered when `fft.filter.flag` is false or the
  `filter` mapping is absent; `window_averaged_fft` on a CSV group no longer
  stops with `UnboundLocalError` (or `KeyError` for a filter without `flag`).
