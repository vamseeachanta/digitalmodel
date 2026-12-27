- `PowerLawSNCurve` and `BilinearSNCurve` now reject invalid stress ranges
  with `ValueError` (#6564 item 5). NaN previously gave infinite life on
  two-slope power laws and zero cycles on single-slope and bilinear curves.
  Both methods reject masked entries, text, byte buffers and non-real,
  non-finite or negative ranges. Zero still gives infinite life. Extreme
  ranges retain representable cycle counts and raise `ValueError` if the
  range or life above the fatigue limit cannot fit in a float after any cap.
  Bilinear curves also return arrays for numeric lists, tuples and Series.
  Integer coefficients, including Python integers beyond int64 such as
  `10**6 * 200**6`, are converted to float before evaluation; a boolean,
  non-finite or non-positive coefficient or slope raises at evaluation.
