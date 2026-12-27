- hydrodynamics.sloshing (#6297): `api650_convective_period` refuses NaN,
  infinity, bool and non-numeric diameter or fill height, and an H/D ratio
  so small that tanh(3.68 H/D) underflows to 0, with `ValueError`; it returned
  `nan`, the deep-water limit or raised `ZeroDivisionError` before.
  The implementation map's `sloshing.py` digests and five member lines are
  refreshed to match.
