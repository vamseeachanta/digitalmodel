# Topside angle and large-angle righting arm

Flare increases the righting arm (GZ) at every heel of the generic section studied here, and tumblehome reduces it. The flared deck edge immerses earlier: 25.5 deg at +20 deg flare against 30.7 deg at 10 deg tumblehome. Over the -10 to +20 deg sweep at equal displacement, draft and KG, the maximum GZ rises from 0.573 m to 1.288 m.

Refs [#4704](https://github.com/vamseeachanta/digitalmodel/issues/4704). Module: `digitalmodel.naval_architecture.topside_gz`. Study input: `examples/naval_architecture/topside_study.yml`.

## Model

- **Section.** The underwater form is the parametric midship section (`hull_library.parametric_form.midship_section`). Above the waterline the side continues to the deck at the topside angle, measured from vertical: positive is flare, negative is tumblehome. The deck is flat; camber is not modelled. The topside angle does not change the underwater form, so displacement, KB, BM and GM are the same for every angle.
- **Righting arm.** Direct integration of the heeled section of a prismatic body (constant section over the length), from 0 to 90 deg in 1 deg steps. At each heel the waterline is moved until the immersed area equals the upright immersed area, so displacement is constant. Then `GZ = y_B - KG sin(phi)`. Trim is not free. A ship whose ends differ from its midship section has a different curve, so these results compare topside angles only. They are not the hydrostatics of a real hull.
- **Adjusted KG.** The change in topside steel is added at its own height and the same mass is removed at G, so displacement stays equal. Per side, the side shell above the waterline has a slant height of `(D - T)/cos(theta)`, centred at `(T + D)/2`. The deck breadth is `B + 2(D - T) tan(theta)`, at height `D`. The plate masses in the study YAML (0.12 t/m² side, 0.10 t/m² deck) are illustrative inputs, not derived values.

## Verification

`tests/naval_architecture/test_topside_gz.py` (24 tests):

| Check | Closed form | Agreement |
|---|---|---|
| Box barge B 20 m, D 10 m, T 6 m, KG 7 m, 1 to 21.5 deg | wall-sided `GZ = sin(phi)(GM + BM tan²(phi)/2)`, GM 1.556 m, BM 5.556 m | relative 1e-9 |
| Box barge deck-edge immersion | `atan((D - T)/(B/2)) = 21.801 deg` | 1e-6 deg |
| Box barge heeled 90 deg | worked by hand: GZ = 5 - 7 = -2.000 m | 1e-9 m |
| Circular section R 5 m, half immersed, KG 3 m, 5 to 180 deg | `GZ = (z_centre - KG) sin(phi) = 2 sin(phi)` | 1e-5 m (3,600-point polygon) |

Past deck-edge immersion, the box GZ at 30 deg is below 0.8 of the wall-sided value; the test checks this. The 90 deg hand case and the circle check the large-angle range.

## Results

![GZ curves for topside angles from -10 to +20 deg](topside/topside-gz-family.png)

Hull: L 120 m, B 20 m, T 6.5 m, D 12 m, bilge radius 2 m, KG 8.0 m, GM 0.486 m. The full tables for both KG sets are in [`topside/topside-study-tables.md`](topside/topside-study-tables.md).

| Topside (deg) | Max GZ (m) | at (deg) | Deck edge immersion (deg) | Deck breadth (m) | Area 0-30 (m·rad) | Area 0-40 (m·rad) | GZ at 30 deg (m) |
|---|---|---|---|---|---|---|---|
| -10 | 0.573 | 37 | 30.7 | 18.060 | 0.0829 | 0.1772 | 0.444 |
| 0 | 0.798 | 37 | 28.8 | 20.000 | 0.1187 | 0.2518 | 0.658 |
| +20 | 1.288 | 37 | 25.5 | 24.004 | 0.2059 | 0.4238 | 1.132 |

Table: equal KG 8.0 m. The maximum GZ is at 37 deg for every angle; the underwater form, and so the emergence of the opposite bilge, is the same for all of them.

With KG adjusted for the topside steel, KG moves from 7.994 m (-10 deg) to 8.013 m (+20 deg). The maximum GZ at +20 deg becomes 1.280 m.

## Criteria

The values are those of IMO IS Code 2008 (Res. MSC.267(85)) Part A 2.2, computed by `damage_stability.check_imo_intact_stability`. A generic section has no downflooding angle, so no pass is stated: a criterion the curve meets is reported as not evaluated. The weather criterion (Part A 2.3, `compliance.check_imo_weather`) is not run, because it needs windage area and lever, which a section does not give.

## Reproduce

```
python examples/naval_architecture/topside_study.py examples/naval_architecture/topside_study.yml docs/domains/naval_architecture/topside
```
