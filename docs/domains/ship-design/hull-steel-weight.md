# Hull steel from a closed surface

Use this take-off to budget structural steel from supplied scantlings. Strength
and agreement with a built vessel are **not established**. Add outfit, machinery
and superstructure separately in the weight register.

| Case | This tool | Reference | Difference |
|---|---:|---:|---:|
| Box skin, hand calculation (t) | 160.1400 | 160.1400 | 0.0000 |
| Framed box, barge_structure structural (t) | 300.40636 | 300.41 | -0.00364 |
| Cylinder, 256 sides (t) | 36.15724 | 36.15993 | -0.00268 |
| Wigley midship plate (m²) | 47.45660 | 47.50000 | -0.04340 |
| Box plus minor steel, coaster regression (t) | 324.44 | 438.95–520.24 | -114.51 vs lower end |

Differences subtract the reference before rounding for display. The barge
module rounds its structural row to hundredths of a tonne. The regression
compares different vessel classes.

## Inputs and scope

The analytic cases reuse `base()` in `tests/hydrodynamics/hull_library/test_barge_structure.py`.
The box measures 60 × 15 × 4 m at 2.5 m draft. Frame spacing is 2.4 m
and longitudinal spacing is 600.000 mm. The existing barge estimator
supplies steel density 7.85 t/m³, bottom 9.000 mm, sides and ends 8.500 mm
and deck 8.000 mm. These are software fixtures, with no claim about a particular vessel.
The hand check multiplies each rectangle's area by thickness and density.

For the framed box the script divides member volumes from the barge sections
and counts by their plate areas. End stiffeners belong to the side zone.
Internal cuts divide the box equally, with the collision plate at the forwardmost
cut. Locations are immaterial to this mass comparison. The barge method offsets
angle centroids from the plating, so the comparison does not establish VCG.
Openings, brackets and welds are zero for the structural comparison.

| Framed box | Area (m²) | Mass (t) | LCG (m) | TCG (m) | VCG (m) |
|---|---:|---:|---:|---:|---:|
| bottom | 900.00 | 102.607 | 30.000 | 0.000 | 0.000 |
| side | 600.00 | 60.646 | 30.000 | 0.000 | 2.000 |
| deck | 900.00 | 80.768 | 30.000 | 0.000 | 4.000 |
| transverse bulkhead | 300.00 | 22.199 | 30.212 | 0.000 | 2.000 |
| longitudinal bulkhead | 480.00 | 34.186 | 30.000 | 0.000 | 2.000 |
| total | 3180.00 | 300.406 | 30.016 | 0.000 | 1.855 |

Centres use the aft end, centreline and baseline as datums. The collision plate
is 6.500 mm thick and the other bulkheads are 6.000 mm thick.
The longitudinal centre depends on the test layout. The barge estimator
provides counts without as-built stations.

## Mesh refinement

| Sides | This tool (t) | Exact (t) | Difference (t) |
|---:|---:|---:|---:|
| 16 | 35.47780 | 36.15993 | -0.68213 |
| 32 | 35.98850 | 36.15993 | -0.17143 |
| 64 | 36.11701 | 36.15993 | -0.04291 |
| 128 | 36.14920 | 36.15993 | -0.01073 |
| 256 | 36.15724 | 36.15993 | -0.00268 |

The vertical cylinder has diameter equal to box beam and height equal to box
depth. Each end has area πr² and the side has area 2πrD. Only the polygon
resolution varies. The shell thicknesses stay fixed.

![Wigley section and deck plan](hull-steel-weight.svg)

The Wigley fixture uses the box dimensions and draft. The orange cuts follow
the waterline, centreline and midship plane. Integrating the parabolic breadth
below draft and the constant breadth above gives midship area B(D − T/3).

## External evidence

[Aasen and Bjørhovde, SAWE paper 3505 (2010), p. 11, formula 1 and table 3](https://shipweight.com/wp-content/uploads/2024/04/SAWE%202010%20-%20Paper%203505%20Early%20Stage%20Weight%20and%20CoG%20Estimation%20using%20Parametric%20Formulas%20and%20Regression%20on%20Historical%20Data.pdf#page=11) gives the Watson and
Gilfillan regression. With no erections or houses, E = L(B + T) + 0.85L(D − T) = 1126.5 and the box block coefficient at 0.8D is unity. The coaster range
1000 < E < 2000 gives K = 0.027–0.032 in K E^1.36 [1 + 0.5(Cb − 0.70)].
The table has no barge row. Only this comparison adds the existing barge
module's combined minor steel allowance of 8% to structural mass.
The spread is neither an uncertainty interval nor a pass criterion.

[WWF, Danube ship design study (2009), pp. 112–114, weight chart](https://wwfeu.awsassets.panda.org/downloads/iww_danube_ship_design___final___december_2009.pdf#page=114) reports
316 t of steel for the existing general cargo barge. The comparison lacks
a reproducible closed surface, complete plate and member schedule and
allowance breakdown. No public case with all those inputs was identified.

## Running the calculation

Use `hull_steel_weight` in `digitalmodel.naval_architecture.hull_steel_weight`.
Build a validated `TriMesh` in metres, x forward, y port and z up from the
baseline. Open or inward surfaces fail at construction. Give the AP coordinate
and centre the mesh on y = 0. Use the physical deck closure. By default,
faces closer to horizontal than vertical are bottom or deck by normal sign.
Supply `face_zones` for a known bilge or strake boundary.

Enter each internal plate as a mesh coordinate paired with a `Scantling`.
A plane spans the whole interior including separate lobes. Each closed shell
is cut on its own and the regions are joined, so pontoons touching along a face
keep both areas and any opening between them. Each scantling takes
a plate thickness and either an equivalent framing thickness or a member
area divided by frame spacing. Openings reduce plate mass uniformly.
Brackets and welds each multiply the sum of net plate and framing mass.
All share the surface centroid. Local openings and discrete framing offsets
need separate treatment.

`elements` follows input order within type. `by_type` and `total` give gross
area, masses and mass-weighted centres, positive forward from AP, starboard
and above baseline. Write `result.svg` as UTF-8. Where no shell crosses the
mid-length station the section view carries only its title, marked no hull
section. Pass `result.to_register()`
to `weight_control.rollup` or `write_register_csv`. The register uses point
masses, so the export does not preserve distributed inertia.

To roll up the framed box without additional register margins, run

```python
from scripts.reusable.check_hull_steel import box_checks
from digitalmodel.naval_architecture.weight_control import MarginPolicy, rollup

_, _, _, framed = box_checks()
register = framed.to_register()
print(rollup(register, MarginPolicy.none()).total)
```

Reproduce this page and drawing with `python scripts/reusable/check_hull_steel.py`.

## Continual improvement

Seek an open as-built hull with a matching steel schedule and measured steel
mass to establish physical accuracy independently of the analytic checks.
