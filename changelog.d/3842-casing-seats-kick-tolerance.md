- well.drilling.casing_seats (#3842): bottom-up casing seat selection from
  piecewise-linear pore and fracture EMW profiles, static single-bubble kick
  tolerance per section, and `compare_seat_methods`, which reports the
  top-down `DualGradientScreen.casing_design` seats beside the bottom-up seats
  with the criterion that set each seat. Screening basis only. An influx
  height limit at or above the open-section length raises
  `InfluxAboveShoeRefused` instead of reporting a capped volume.
