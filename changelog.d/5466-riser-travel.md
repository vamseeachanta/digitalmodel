- drilling_riser.heave_response (#5466): `riser_travel` gives set-down from steady plus
  dynamic offset (L - sqrt(L^2 - X^2), fixed riser length), static stretch (T L - w L^2/2)/EA, up and down travel
  from heave, tide and draft change, and the margin to each stop, with a FAIL in words for
  a negative margin. Each part is listed; parts add arithmetically (peaks assumed to
  coincide). Missing inputs are refused by name. Worked cases at 6,000 ft and 10,000 ft with
  invented inputs: `docs/domains/risers/riser-travel-at-tensioner.md`.
