- structural.stress (#6316): `calculate_maximum_tension` counts the full
  outer-fibre bending stress |M|*ro/I (it counted half the inner-fibre value,
  and a negative moment raised the admissible tension); the 0.2 % offset yield
  uses the line E*(strain - 0.002), interpolates the crossing and is None when
  no samples bracket it; the strain-driven plasticity solver no longer adds
  plastic strain to the applied total strain, and its last history entry
  equals the applied strain exactly.
