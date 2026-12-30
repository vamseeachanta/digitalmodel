- `resolve_pressure_value` now rejects numeric strings and NumPy Booleans.
  It accepts finite real pressures of either sign. A fluid column requires
  finite, nonnegative `fluid_density` (psi/in) and `fluid_column` (ft) and
  must yield a finite pressure.
  API STD 2RD collapse sizing, API RP 1111 propagation sizing and the
  `custom` DNV-OS-F101 routes use this resolver. API STD 2RD and API RP 1111
  burst sizing are unchanged.
