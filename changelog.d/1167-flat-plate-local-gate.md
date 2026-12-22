- solvers.openfoam flat plate (#1167): `plate_blasius_errors` gives local Cf(x)
  and delta99(x) errors against Blasius on the prescribed stream U at all 187
  developed stations, refuses missing or repeated plate faces, and reports the
  edge-velocity comparison separately as a diagnostic. The v2606 builder solve
  does not yet meet the 5% gate on U (Cf max 5.189%), so the solve test is an
  expected failure; the reader keeps an existing `fp.foam` marker.
