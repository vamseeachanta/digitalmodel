# Vertical lift riser for deep-sea mining

## Notepad

**Design question.** How do solids concentration, slurry slip and
suspended equipment change transport capacity, top tension and axial
periods? Track compression during changes in flow and heave.

**Starting point.** The [string model](../../../../src/digitalmodel/subsea/mining_riser.py)
covers slurry density, hanging weight and axial modes. The [flow screens](../../../../src/digitalmodel/subsea/lift_flow_screening.py)
include settling and vertical transport. The [method guide](../mining-lift-screening.md)
cites transport research and rod mechanics. The [design basis](../../../../src/digitalmodel/subsea/lift_design_basis.py)
adopts no mining-specific design standard or acceptance factors.

**Gap.** Static inventory snapshots do not track a moving solids front.
Slip needs calibration, slugging is unevaluated and the flow and
structural calculations are uncoupled.

## Next three steps

1. Repeat the [lift example](../lift-riser-analysis.md) for water and slurry. Check submerged weight and the uniform rod period by hand.
2. Compare predicted solids transport with measured slip over a documented range of particle sizes and concentrations.
3. Couple a pump stop and restart to axial motion. Publish transport rate, minimum tension and heave sensitivity with calibration limits.

[All riser road maps](README.md)
