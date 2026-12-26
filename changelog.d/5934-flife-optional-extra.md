- fatigue.spectral_flife_crosscheck (#5934): `crosscheck_spectral_fatigue` reports the in-house and
  FLife Dirlik damage rates on one stress PSD, with their relative difference, and the FLife
  Jiao-Moan two-band rate at a required split frequency. FLife is the optional extra
  `digitalmodel[flife]` (3.0.1); without it the function raises ImportError naming the extra.
