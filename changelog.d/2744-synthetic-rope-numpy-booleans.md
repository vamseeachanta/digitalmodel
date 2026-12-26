- synthetic_rope_mooring_fatigue (#2744 items 1 and 8): numeric inputs are now read through
  `digitalmodel.common.validate.finite`, so a NumPy boolean (read as 1.0 or 0.0 before), bytes,
  a one-element array, a masked entry or complex value is refused with an error naming the
  field, and a model block or line written as text raises ValueError instead of
  AttributeError. Empty line overrides now raise instead of selecting the global model.
  The screen rejects unrepresentable cycle counts, lives and non-finite margins.
  Numeric strings and NumPy real scalars are still accepted. Gates G0 and G2
  of the knowledge pack cite executable test nodes; G0 is recorded as FAIL on provenance.
