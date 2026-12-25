- signal_processing.time_series (#6004): `fft_window_analysis` in the alternate
  class (`time_series_components_bop.py`) and in
  `infrastructure.utils.time_series_components` averages K window spectra by
  dividing by K, not K + 1. Averaged power and coefficients were low by
  K/(K + 1): 20 % for 4 windows, 33 % for 2, 50 % for 1.
