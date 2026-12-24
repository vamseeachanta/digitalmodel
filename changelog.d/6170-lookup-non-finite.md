- lookup (#6170): `lookup` and `spread` raise ValueError naming the axis for a
  NaN or infinite coordinate, instead of returning NaN marked as trusted.
