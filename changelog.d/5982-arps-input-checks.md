- marine_ops.arps (#5982): `arps_rate` and `arps_cumulative` raise ValueError
  for NaN or negative days, NaN, infinite or negative decline, and b outside
  [0, 1]. Infinite days remains allowed for the volume to the economic limit.
