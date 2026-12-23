- marine_ops.installation (#6013): `weather_window_operability` refuses NaN,
  infinite or negative occurrence counts and a count array whose shape does not
  match the Hs and Tp bins; a negative count had reported 100 % workability.
