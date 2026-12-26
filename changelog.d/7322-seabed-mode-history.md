- geotechnical.seabed_nonlinear_soil (#7322): `penetration_history_response`
  switches the Randolph and Quiggin (2009) contact modes over a penetration
  history (pp. 2-3, Figure 1: not in contact, initial penetration, uplift,
  repenetration, with repenetration after a break of contact) and carries
  zmax and zP=0, which it locates inside the step where the unbounded uplift
  resistance crosses zero. Repenetration before any suction has started is
  refused as not established (Eq 14 needs zP=0). Soil buoyancy is excluded.
