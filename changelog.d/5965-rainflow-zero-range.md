- fatigue.rainflow (#5965): a constant or one-point history counts no cycle,
  and `stress_histogram` leaves out zero-range rows instead of moving them to a
  positive bin centre, so `fatigue_life` gives damage 0 for such a history
  (was 1.2096787390787527e-24 for 100 x 50.0 MPa, class D in air).
  `stress_histogram` raises ValueError naming a missing 'stress_range' or
  'cycles' column.
