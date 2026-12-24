- fatigue.rainflow (#5965): a constant or one-point history counts no cycle,
  and `stress_histogram` leaves out zero-range rows instead of moving them to a
  positive bin centre, so `fatigue_life` gives damage 0 for such a history
  (was 1.2096787390787527e-24 for 100 x 50.0 MPa, class D in air).
  `stress_histogram` raises ValueError naming a missing 'stress_range' or
  'cycles' column.
- mooring_fatigue (#5965): a constant `stress_history_MPa`/`tension_history_kN`
  gives damage 0; `n_bins` must be a whole number of at least 1 (0 bins
  dropped every cycle and passed a moving line). `assess_fatigue` and the
  connector fatigue check still refuse histories of fewer than two samples.
