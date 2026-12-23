# Spud pile lateral stiffness with guide clearance

**A spud in a guide with clearance gives no load inside the clearance, then a cantilever of stiffness k = 3EI/L³.** `digitalmodel.subsea.mooring_analysis.spud_pile` returns the load-deflection curve, the bending moment and stress at the point of fixity, and the sensitivity to the fixity depth and the clearance.

L runs from the guide to the assumed point of fixity below the mudline. The guide rides on the barge, so L changes with water level and draft; `free_length_m` takes the guide height above the keel, the draft, the water level, the mudline level and the fixity depth.

| Input | Basis |
|---|---|
| Depth to fixity | Required, with a source label. A cited source such as UFC 4-159-03 or API RP 2GEO is to be checked by the user; no value is embedded |
| Guide clearance | Required, with a source label (guide drawing or survey) |
| Young's modulus | Required, with a source label, in kPa |

Table 1. Required inputs of the spud pile calculation.

Hand-worked test: a round tube of 0.5 m outside diameter and 0.05 m wall has I = 1.811 × 10⁻³ m⁴ and Z = 7.245 × 10⁻³ m³. With E = 2.0 × 10⁸ kPa and L = 10 m, k = 1086.8 kN/m; a 0.15 m guide movement across a 0.05 m clearance gives 108.7 kN, a moment of 1086.8 kN m at fixity and a bending stress of 150 MPa. `spring_table` returns the curve as exact corner points for use as a spring table.

Not modelled: soil stiffness above the fixity point (see `geotechnical/lateral_soil_response.py`), local guide and wall stiffness, friction, axial load.
