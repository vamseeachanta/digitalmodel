- `naval_architecture.semisub_stability`: the flooded-compartment trim now uses the
  longitudinal free-surface correction (#6198). The free-trim balance took KG + FSC_T, the
  transverse correction, which understates the trim of tanks long in x. Heel still uses
  FSC_T. For the example ring semi with a forward cross-pontoon void (x 24..36, y -5..5,
  z 0..8 m, 95 %), the trim is -13.460 m by the head, before -12.263 m, and the damaged GM
  is 5.491 m, before 5.440 m. `compartment_flooding.damaged_stability` takes an optional
  `kg_fluid_long_m` (default `kg_fluid_m`, so other callers are unchanged).
