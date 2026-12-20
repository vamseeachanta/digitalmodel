- marine_ops.marine_engineering.calm_buoy_fatigue (#4968): `compute_fatigue_life` and
  `ScatterDiagramFatigue.compute` run again. They take a DNV-OS-E301 stress-range curve
  from `mooring_fatigue.curves`, a required `nominal_diameter_mm` (nominal area per
  DNV-OS-E301 (October 2008) Ch.2 Sec.2 F102) and the history duration in seconds, and
  scale the history damage to the design life (F103). Design life and the inspection
  divisor have no default. The legacy `CHAIN_SN_SEAWATER` and `WIRE_ROPE_SN_SEAWATER`
  constants are refused. The `calm_buoy` damage hold in `fatigue.counting_contract` is removed.
