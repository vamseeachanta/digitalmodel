- `well.gas_column.pressure_profile` now keeps the converged pressure and
  recalculates Z at each step. The previous stopping rule could leave the
  wellhead pressure too high or too low (#9731).
