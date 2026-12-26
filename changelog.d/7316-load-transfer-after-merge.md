- geotechnical.pile_load_transfer (#7316, after-merge read of #7350): an unplugged
  pile's internal friction now mobilises on the slice t-z springs (perimeter
  pi (D + Di)) and only the annulus bearing is on the Q-z curve, so
  `case_load_displacement` gives smaller head displacements at working loads
  for offshore-size piles (dense sand D 1.5 m, L 20 m at half capacity:
  8.565 -> 6.111 mm; a small sand pile at light load can move more);
  a clay slice with Su = 0 gives a zero curve instead of an error; CPT, tension
  and `open_lower_bound` cases are refused with a clear message; inputs are
  checked with `digitalmodel.common.validate`.
