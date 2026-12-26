- seismic.peak_motion (#1182): `peak_ground_motion` gives PGA, PGV and PGD of
  one record, integrating the acceleration from rest by the trapezoidal rule
  with no baseline correction; it refuses non-finite, non-real, mismatched or
  non-increasing samples.
