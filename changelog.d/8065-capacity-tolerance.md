- power.generation_screens (#8065): `generation_capacity_reliability` compares
  capacity against load with one tolerance throughout (`CAPACITY_TOLERANCE_MW`),
  so decimal unit ratings whose binary sum falls 3.6e-15 MW short no longer fail
  an exactly met N+k criterion or raise the installed-capacity warning.
