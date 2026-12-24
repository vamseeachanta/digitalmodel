- marine_ops.arps (#5980): `arps_cumulative` returns 0 when the economic-limit
  rate is at or above qi, instead of a negative volume (or qi * days at zero
  decline). Cases with limit below qi are unchanged.
