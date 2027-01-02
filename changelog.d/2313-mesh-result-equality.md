- Mesh hydrostatics results compare array masks and values exactly, including
  nested measurements, and require a `Quantity` for each result item (#2313).
  A nested `HydrostaticsResult` compares its own input hash and conventions.
  Passing a result as the conventions mapping itself now raises `TypeError`.
