# Naval architecture value examples

## Summary

The value tests add independent arithmetic examples for resistance coefficients,
box-hull loading and lumped hull-girder geometry. Inputs are synthetic; the tests
do not qualify an operational loading condition. All resistance coefficient
examples pass; the published resistance example is checked separately.

## Revision history

| Revision | Date | Change and reason |
| --- | --- | --- |
| 1 | 2026-10-22 | Add scalar and box-hull examples to distinguish arithmetic coverage from source and model limits. |
| 2 | 2026-12-02 | Identify the implemented coefficient editions and remaining primary-source gap; retire the corrected upper-branch expected-failure note. |
| 3 | 2026-12-19 | Replace the public transcription of the 1982 paper by the paper itself; correct c3, c5 and c15 (issue #2020). |

## Sources and qualification

| Key | Opened source and edition | Location used | Evidence class |
| --- | --- | --- | --- |
| H82 | [*An approximate power prediction method*, International Shipbuilding Progress 29 (335), 1982](https://moodle2.units.it/pluginfile.php/493107/mod_resource/content/0/Holtrop%20calcolo%20statistico%20resistenza.pdf) | Pages 166–168 | Primary paper, open university copy |
| S20 | [*Principles of Ship Performance*, Summer 2020 edition](https://usna.edu/NAOE/_files/documents/Courses/EN400/EN400_Course_Notes%2C_Summer_2020.pdf) | Section 1.7.7 and Appendix C, sections 2.9.5, 3.3, 4.7.1, 5.3 and 6.2 | Hand examples apply the course relations to synthetic inputs |
| IS08 | [IMO Resolution MSC.267(85), International Code on Intact Stability, 2008](https://wwwcdn.imo.org/localresources/en/KnowledgeCentre/IndexofIMOResolutions/MSCResolutions/MSC.267(85).pdf) | Part A, section 2.2.4 | Public rule: initial GM criterion only |
| E | [Element model](../../../src/digitalmodel/naval_architecture/hull_girder_smith.py) | `HullGirderElement.stress` docstring | Documented software model, not an independent physical validation |

S20 and IS08 were retrieved on 2026-10-22 and H82 on 2026-12-19, all with HTTP 200.
Source-byte SHA-256 digests are:

| Key | Digest |
| --- | --- |
| H82 | `3bcdf4138a95bfa7813b360279bcbb746975b757af4cc4b669bc2261521210da` |
| S20 | `f8f4807492bffcc61cfe1b03bc7a0f457d7ab5209bb0404bba44a4e363be7cec` |
| IS08 | `d04db58f4af735d3d98221eb3c040fca23739b5d87197dd857279ea22f7f2a13` |

The [publisher's textbook page](https://www.sname.org/principles-naval-architecture-series)
redirected to authentication. An accessible edition of the wall-sided stability
text cited by the module was not obtained. Nonzero wall-sided GZ values and GZ
areas remain unqualified against a textbook. The tests check the assumed
formula by analytic integration, sign reflection and the upright limit.

## Resistance formulation

The coefficients follow the 1982 paper. The source copy, the comparison with the
published example and the corrected terms are in the
[Holtrop-Mennen check](../naval_architecture/holtrop-reference-qualification.md).

## Resistance coefficient examples

The scalar inputs are independent of the published example and its fixture.

| Functions | Examples and independent expectation |
| --- | --- |
| `length_of_run` | Centred and shifted buoyancy centre; substitute the prescribed inputs into H82's length-of-run expression |
| `coeff_c7` | One hand point in each of the narrow, intermediate and broad beam/length regimes |
| `coeff_c12` | One point below, inside and above the transition interval; upper regime now passes the independently calculated power-law value |
| `coeff_c13` | Three supplied stern coefficients, using the linear expression in H82 |
| `coeff_c2`, `coeff_c3` | Zero-bulb limit plus one finite exponential and two finite bulb-area calculations, with bulb height zero and 1 m |
| `coeff_c4`, `coeff_c5` | Draft-ratio cap, no-transom limit and one finite transom-area point |
| `coeff_c15`, `coeff_c16` | Interior points in every source regime, and the c15 transition at 512 |
| `lambda_wave`, `exponent_m1`, `exponent_m2` | Both length/beam regimes, the transition itself and one calculation of each exponent |
| `half_angle_of_entrance`, `coeff_c1` | Two drafts of one synthetic geometry check displacement-volume dependence against H82 |

Each test docstring gives the source expression, substituted terms and expected
literal. Decimal expectations are stored independently of the application.
Relative tolerance `1e-9` permits rounding of powers and exponentials; it does not
represent resistance prediction accuracy.

## Worked box-hull example

The prescribed inputs are length 40 m, beam 10 m, depth 8 m, mass 800 t,
longitudinal centroid 20 m, vertical centroid 2 m and water density 1 t/m³.
The density is an explicit example input. Uniform mass occupies the full length.
Using S20 hydrostatics and moments:

| Quantity | Hand method | Answer |
| --- | --- | --- |
| Volume | mass / density | 800 m³ |
| Draft | 800 / (40 × 10) | 2 m |
| KB | draft / 2 | 1 m |
| Transverse BM | 10² / (12 × 2) | 25/6 m |
| Transverse GM | 1 + 25/6 − 2 | 19/6 m |
| Trim | longitudinal centroid equals midlength | 0 m |
| Weight and buoyancy density | 800 / 40 | 20 t/m each |
| Still-water shear and moment | integrate buoyancy minus weight | zero throughout |

The following settings reproduce the example through the public mapping API:

```python
from digitalmodel.naval_architecture.loading_computer import run_loading_computer

settings = {
    "hull": {"length_m": 40, "beam_m": 10, "depth_m": 8},
    "water_density_t_m3": 1,
    "weight_items": [
        {"name": "uniform mass", "weight_t": 800, "lcg_m": 20,
         "vcg_m": 2, "length_m": 40},
    ],
    "max_heel_deg": 40,
    "heel_step_deg": 10,
    "longitudinal_strength": {"n_stations": 41, "allowable_bending_t_m": 1},
    "damage_cases": [
        {"name": "sealed", "length_m": 4, "x_center_m": 20, "permeability": 0},
    ],
}
result = run_loading_computer(settings)
```

The end-to-end value test checks the draft, GM, heel grid, unchanged sealed-case
draft and zero shear/moment. The bending allowance is a stipulated example input,
not a regulatory limit. No aggregate stability acceptance is inferred from the
zero still-water bending result.
Omitting `damage_cases`, supplying an empty list or leaving the YAML field
blank gives an empty damage result. Each supplied case is checked separately.

A separate centroid example uses weights 100, 200 and 300 t at longitudinal
coordinates 2, 5 and 8 m and vertical coordinates 1, 2 and 3 m. The total is
600 t; first moments are 3600 and 1400 t·m; centroids are 6 m and 7/3 m. Empty
input is rejected because a positive total mass is required.

For intact stability, the same box has GM = 19/6 m. The isolated IS08 initial-GM
criterion is tested below, at and above its published minimum. The other criteria
are not independently qualified by these tests. The requested heel plot can
extend beyond deck immersion or bilge emergence at either end. The IMO
screen uses only the valid part of the requested plot. The reported 30° and
40° areas integrate to their named angles even on a shorter plot. An area
is unavailable (`null`) if the wall-sided limit is unknown or if that limit
or a supplied downflooding angle falls short of the named angle. A missing
wall-sided limit leaves the GZ criteria unevaluated. The initial GM check
remains independent.

For a fully flooded centred compartment 4 m long and spanning the beam, the
lost-buoyancy relation in S20 section 4.7.1 preserves mass and effective displaced
volume. The remaining waterplane is 400 − 40 = 360 m². Thus 360 T′ = 800,
T′ = 20/9 m and sinkage = 2/9 m. The remaining transverse inertia
is 3000 m⁴ and volume remains 800 m³, so BM′ = 15/4 m, KB′ = 10/9 m and
GM′ = 103/36 m. Zero permeability independently
checks the unchanged-draft, unchanged-inertia and unchanged-GM limit.

Parallel sinkage preserves the existing trim. In a separate 100 m by 16 m
box carrying 8,000 t at a water density of 1 t/m³, flooding the central
15 m leaves a mean draft of 8,000 / (85 × 16) = 5.88235 m. With KG 6.5 m
and the centre of gravity 1 m forward of midship, intact trim is
100 / (2.5 + 100² / 60 − 6.5) = 0.61475 m. The forward draft is 6.18973 m
and exceeds the 6 m depth. Flooding away from midship can change trim
further, so the screen withholds a pass in that case.

For an off-centre compartment, the intact draft at its centre equals the
average immersion over its length. Consider a 100 m by 20 m box of depth
5.9 m carrying 8,000 t in fresh water of density 1 t/m³. At KG 2 m and
LCG 25/6 m forward of midship, mean draft is 4 m and trim by the bow is
100 × (25/6) / (2 + 100² / 48 − 2) = 2 m. The intact draft at distance
x from aft is 3 + 2x/100 m.

A fully permeable 20 m compartment spanning the beam leaves 1,600 m² of
waterplane. By S20 section 4.7.1 the remaining waterplane must regain the
lost volume. Holding trim fixed gives the following screening results.

| Centre from aft | Intact local draft | Lost volume | Sinkage | Forward draft | Screen |
| --- | --- | --- | --- | --- | --- |
| 10 m | 3.2 m | 1,280 m³ | 0.8 m | 5.8 m | Additional trim unknown, verdict withheld |
| 90 m | 4.8 m | 1,920 m³ | 1.2 m | 6.2 m | Exceeds depth by 0.3 m, fail |

### Residual GM after forward flooding

The forward case fails on stability alone if the depth is increased to 10 m,
KG is raised to 9.2 m and LCG is set to 50 + 2 × (2 + 100²/48 − 9.2)/100 m.
These inputs preserve the 2 m trim and 1.2 m sinkage. The deepest hull draft
is 6.2 m, but buoyancy ends at x = 80 m. Over the remaining length, draft
increases from a = 4.2 m to b = 5.8 m.

By S20 section 2.9.5, KB′ is the vertical first moment of the remaining
buoyancy divided by its volume. Integrating the squared local draft divided
by two over the remaining waterplane gives (a² + ab + b²) / [3(a + b)] =
75.64/30 = 2.521333 m. The intact KB of the model is T/2 = 2 m, but the same
integral over the intact trimmed hull gives (T² + t²/12)/(2T) = 2.041667 m.
The model applies only the change in the first moment to the intact T/2
basis, so the damaged GM and the GM reduction use one basis, and a
compartment of vanishing permeability returns the intact GM. The basis
correction is t²/(24T) = 4/96 = 0.041667 m.

| Quantity | Calculation | Result |
| --- | --- | --- |
| KB′ | 2 + (2.521333 − 2.041667) | 2.479667 m |
| BM′ | 80 × 20³ / (12 × 8,000) | 6.666667 m |
| GM′ | KB′ + BM′ − 9.2 m | −0.053667 m |

GM′ falls 0.103667 m below the model's 0.05 m screening floor. On the exact
fixed-trim basis GM′ is −0.012 m and the verdict is the same. Additional
trim and list remain unknown. A coupled solution would add bow trim, which
immerses the deck forward; the fixed-trim result is a screening verdict only.

## Hull-girder examples

The rectangular section is 4 m wide and 6 m high with wall thickness 1/5 m.
The inner rectangle is 18/5 m by 28/5 m. By S20 Appendix C and section 6.2.3:

- Second moment: I = [4 × 6³ − (18/5) × (28/5)³] / 12 m⁴.
- Extreme-fibre distance: c = 3 m.
- Elastic section modulus: Z = I/c = 4024/625 m³.

The API sums point areas and neglects each strip's own inertia. The test uses
1000 midpoint strips per wall; its tolerance bounds the omitted inertia and the
small displacement of the outermost strip from the physical extreme fibre.
This distinguishes a lumped approximation from exact finite-thickness geometry.

The element examples prescribe the modulus, yield, compressive capacity and
residual fraction. They check area conversion, elastic stress, the non-buckling
yield plateau and one point on the documented post-buckling curve. They do not
qualify the delegated plate-buckling rule or a material grade.

The strength examples supply the permissible capacity explicitly: section stress
is calculated from moment and modulus with a synthetic capacity provider, and
ultimate-strength factors are explicit inputs. Utilisation is checked at one
half, exactly unity and above unity. Equality passes. No classification-rule
material factor or partial factor is transcribed. Wave bending and shear holders
preserve supplied signed quantities; these holders have no utilisation or
pass/fail member. Their rule-derived loads remain NOT_EVALUATED.

## Longitudinal load boundary conditions

For the uniform floating barge, net load is zero everywhere. For a single central
800 t mass on the same 40 m floating length, uniform buoyancy is 20 t/m. Before
midlength, shear is 20x; after midlength, shear is 20x − 800. Integrating these
triangles gives bending of 1000 t·m at the quarter points and a central peak of
W L/8 = 4000 t·m. S20 section 6.2 establishes the load-curve integration method.
An omitted weight length denotes a point load. The tests check the same peak
on two grids. For a distributed load, the screen checks bending at each block
boundary and each zero of shear between boundaries.

For example, a uniform 4,000 t hull 100 m long carries a 100 t block over
the middle 6 m. The extra buoyancy is 1 t/m. At midship, half the block
acts 1.5 m aft of the cut. The moment is 50² / 2 − 50 × 1.5 = 1,175 t·m,
above the assumed 1,150 t·m limit with either 20 or 21 plotting stations.

Recompute equilibrium after editing weights. The strength screen rejects
displacement or longitudinal centroid mismatches. On the same uniform
100 m hull, increasing a central point load from 80 t to 100 t raises the
peak from 80 × 100 / 8 = 1,000 t·m to 100 × 100 / 8 = 1,250 t·m.
The updated load exceeds the assumed 1,100 t·m limit by 150 t·m.

A simply supported span instead has concentrated end reactions. Its central-load
peak W L/4 follows from reaction W/2 acting through L/2; its shear is constant
between point forces, rather than triangular. The loading API constructs a
floating linear buoyancy distribution and exposes no end-reaction input. The
simply supported case is NOT_EVALUATED rather than assigning the wrong boundary
conditions to a floating calculation.

## Checks and remaining work

The new checks are in `test_holtrop_coefficients_values.py`,
`test_loading_computer_values.py`, `test_hydrostatics_134.py` and
`test_hull_girder_values.py` under `tests/naval_architecture/`.

## Continual improvement

Obtain an accessible edition for the nonzero wall-sided GZ formula, qualify
the delegated buckling and wave-rule calculations independently and add
support reactions for simply supported spans.
