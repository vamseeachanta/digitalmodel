- structural.stress (#6316): `calculate_maximum_tension` counts the full
  outer-fibre bending stress |M|*ro/I (it counted half the inner-fibre value,
  and a negative moment raised the admissible tension); the compression
  limit is -A*(sigma_allow - |M|*ro/I), checked at both fibres (it was
  -A*(sigma_allow + M*(ro - t)/(2*I)) with M signed), and a NumPy integer
  minimum moment no longer wraps under abs(); the 0.2 % offset yield uses
  the line E*(strain - 0.002), interpolates the crossing and is None when no
  samples bracket it; the strain-driven plasticity solver no longer adds
  plastic strain to the applied total strain, and its last history entry
  equals the applied strain exactly. The envelope ends at zero axial force
  at the pure-bending limit (±402.539 kN·m in the example). The demos flag
  empty intervals. Both the solver and the plot reject nonfinite, boolean,
  text and complex moments.
