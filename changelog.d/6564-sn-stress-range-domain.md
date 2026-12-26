- structural.fatigue.sn_curves (#6564 item 5): `PowerLawSNCurve` and
  `BilinearSNCurve` `get_allowable_cycles` refuse a stress range that is not a
  finite, non-negative real number (ValueError). A NaN range gave infinite life
  (two-slope curves such as DNV D) or 0.0 cycles (single-slope power law and
  `BilinearSNCurve`) before.
  Infinities, negatives, booleans, None, complex, masked, time and text values
  are refused too. Valid ranges give the same values as before.
- common.validate (#8038 second read): `finite_values`, and so
  `non_negative_values`, refuse `str`, `bytes` and `bytearray` cells in an
  object array, so text is refused in every container, including a pandas
  text column (object, `string` or `category` dtype). Numeric object arrays
  are accepted as before.
