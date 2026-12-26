- marine_ops.installation (#6013): `weather_window_operability` refuses NaN,
  infinite or negative occurrence counts, a count array whose shape does not
  match the Hs and Tp bins, masked entries, and complex, bool, string or
  `None` counts; a negative count had reported 100 % workability, a masked
  placeholder 99.90 % and a complex NaN count 100 %.
