# Plain pipe static S-lay

The first passing tension in the example search is **578.729 kN**.
Peak bending strain is 0.19991% against the illustrative
0.2% cap. At 578.629 kN it is 0.20004%.
Contact reaches the tip region. Check mesh and local support loads. Mesh sensitivity limits the precision of this threshold.
Project acceptance and physical validation are **not established**.
Screening result. Verify with a qualified engineer before use.

## Use

Run `python scripts/reusable/build_static_slay.py --check` for an exact comparison
with this page. The command without that flag regenerates it and prints
single-case runtime. Floating-point differences can move contact between
nodes on the coarsest mesh and change the small equilibrium residuals.

```python
from digitalmodel.installation.pipelay.static_slay import (
    PipeSection, minimum_lay_tension, static_slay, strain_lookup,
)

case = dict(section=PipeSection(0.4064, 0.0254, 450e6, 210e9, None),
            submerged_weight_n_per_m=108 * 9.81, firing_line_height_m=0,
            stinger_radius_m=200, stinger_exit_angle_deg=60)
result = static_slay(**case, water_depth_m=400, tension_n=600e3)
first = minimum_lay_tension(**case, water_depth_m=400, strain_limit=0.002,
                            lower_n=444800, upper_n=882900, step_n=49050,
                            tolerance_n=100)
table = strain_lookup(**case, water_depth_m=150, tension_n=700e3,
                      depths_m=[120, 237], tensions_n=[600e3, 882900])
```

Use finite real values in metres, newtons, pascals and fractional strains.
Supply a `PipeSection` with positive steel OD, wall thickness, SMYS and
Young's modulus. The wall must be thinner than half the OD. A hardening
exponent of `None` selects linear elasticity.
Specify the arc by length or exit angle. The angle must lie strictly
between 0° and 90° below horizontal in either case.
The stinger radius must exceed the 4 m nose radius and the tip must clear the bed.
Depth, submerged weight, mesh sizes and contact stiffnesses must be positive.
Firing-line height must be nonnegative. Above water, supply dry weight at least equal
to submerged weight. Tension must exceed the weight of the pipe column.

For an empty pipe, `Coating.weights(section)` can supply both line weights.
Pass `coating=Coating(...)` with nonnegative thickness, positive coating, steel
and water densities in kg/m³ and positive gravity in m/s². Bare steel permits
zero coating density. Coating changes weight and displacement only.

Use a positive strain limit, tension bounds, step and optional tolerance.
The search checks all bending magnitudes in ascending order from the lower
bound through the upper bound, stopping at the first pass. It can then
bisect the first fail/pass interval. Narrower
passing bands between grid points can be missed. A failed solve stops the search.
`None` means no tested point passed. Lookup axes are one-dimensional iterables
of positive depths and tensions. Empty axes retain the requested point.
Missing values stop the lookup. The range covers the grid without interpolation.

## Example at 600 kN

| Station | Bending strain (%) | Moment (kN m) |
|---|---:|---:|
| Overbend | 0.17447 | -999.10 |
| Tip | -0.17430 | -998.13 |
| Sagbend | 0.10345 | 592.39 |

Peak hogging and sagging strains are magnitudes. Moments and the strain
vertically over the geometric tip are positive in sagging. The last node with
positive `BeamState.stinger_contact` gives the departure tangent
(60.86° down). The combined `contact` also includes
deck and seabed reactions, which enter the force balance separately.
Deformed chord lengths from lift-off to the interpolated seabed crossing sum
to 454.71 m. Touchdown is 476.28 m
horizontally from the arc origin. Bottom axial tension is 176.10 kN.

## Analytical and equilibrium checks

| Case | This solver | Reference | Difference |
|---|---:|---:|---:|
| Deep bottom tension (kN) | 1383.785 | 1383.454 | +0.330 |
| Deep strain at 1λ (µε) | 98.837 | 96.052 | +2.785 |
| Deep strain at 2λ (µε) | 132.376 | 131.387 | +0.989 |
| Deep strain at 3λ (µε) | 144.679 | 144.386 | +0.293 |
| TGS horizontal balance (kN) | 279.010 | 279.000 | +0.010 |

Differences use unrounded values. The deep check uses the 508 mm pipe at 1500 m and 2624.9 kN with a stiff
bed penalty of 2e9 N/m². With horizontal tension H = T − wh, submerged
weight w and drop h, a = H/w = 1671.58 m and λ = √(EI/H) = 12.71 m.
For small slope near touchdown, differentiating moment equilibrium gives
EI κ″ − H κ = −w. Zero curvature at a rigid bed and matching to w/H
up the span give ε(s) = D/(2a) (1 − exp(−s/λ)). The finite bed compliance
and discrete first contact matter most close to touchdown.
See the [independent derivation](../../../tests/pipelay/test_jlay_stiffened_catenary_check.py).

For the example at 600 kN, summing external forces
and moments about the first node gives ΔFx = 0.00002 N,
ΔFy = -0.00038 N and ΔM = -0.0213 N m.
The reactions include the deck constraint couple and seabed anchor.
Regression bounds are 1 N per force component and 100 N m for this case.
The deep check allows 3% for layer strains and 0.1% for bottom tension.
The mesh and contact sweep allows 2% relative to the finest, stiffest run.
These are numerical checks for the stated cases only.

## Mesh and contact sensitivity

| Fine / coarse controls (m) | Arc penalty (N/m²) | Overbend (µε) | Tip (µε) | Sagbend (µε) |
|---|---:|---:|---:|---:|
| 1 / 8 | 2e+07 | 1733.11 | -1729.64 | 1034.51 |
| 0.5 / 4 | 2e+07 | 1731.90 | -1729.57 | 1034.26 |
| 0.25 / 2 | 2e+07 | 1730.85 | -1728.72 | 1033.76 |
| 1 / 8 | 2e+08 | 1744.63 | -1741.23 | 1034.45 |
| 0.5 / 4 | 2e+08 | 1744.69 | -1742.99 | 1034.47 |
| 0.25 / 2 | 2e+08 | 1742.96 | -1742.49 | 1034.05 |
| 1 / 8 | 2e+09 | 1740.94 | -1733.78 | 1030.26 |
| 0.5 / 4 | 2e+09 | 1747.28 | -1746.62 | 1035.35 |
| 0.25 / 2 | 2e+09 | 1748.61 | -1745.18 | 1034.14 |

All runs in this sweep are at 400 m and 600 kN with the bed penalty at 2e5 N/m². The graded mesh refines
around the nose. Moving contact between nodes makes convergence nonmonotonic.

## Depth and lay tension

Each cell gives overbend / signed tip / sagbend in microstrain.
An asterisk flags elastic bending stress above SMYS.

### 406.4 mm OD × 25.400 mm wall, 108 kg/m submerged

| Depth (m) | 600 kN | 700 kN | 882.9 kN |
|---|---:|---:|---:|
| 120 | 1024.5 / 362.8 / 442.6 | 1025.2 / 308.7 / 368.7 | 1025.6 / 242.6 / 281.8 |
| 150 | 1023.3 / 345.6 / 472.4 | 1024.9 / 297.5 / 389.4 | 1025.8 / 236.3 / 293.9 |
| 237 | 1024.7 / 248.3 / 586.2 | 1024.1 / 243.3 / 464.7 | 1025.1 / 210.7 / 335.5 |

Peak at 150 m and 700 kN is 1024.9 µε. Grid range is 1023.3–1025.8 µε.

### 508 mm OD × 23.800 mm wall, 84.366 kg/m submerged

| Depth (m) | 600 kN | 700 kN | 882.9 kN |
|---|---:|---:|---:|
| 120 | 1278.1 / 341.0 / 408.2 | 1278.2 / 293.7 / 343.3 | 1278.8 / 233.6 / 265.3 |
| 150 | 1278.1 / 325.0 / 428.3 | 1278.4 / 283.3 / 357.4 | 1278.8 / 228.0 / 273.8 |
| 237 | 1277.8 / 249.4 / 498.7 | 1278.4 / 237.2 / 405.8 | 1279.0 / 205.6 / 301.7 |

Peak at 150 m and 700 kN is 1278.4 µε. Grid range is 1277.8–1279.0 µε.

### 812.8 mm OD × 22.200 mm wall, 188 kg/m submerged

| Depth (m) | 600 kN | 700 kN | 882.9 kN |
|---|---:|---:|---:|
| 120 | 2043.1 / 972.1 / 1473.8 | 2043.5 / 867.0 / 1279.0 | 2043.5 / 724.1 / 1011.3 |
| 150 | 2043.0 / 765.4 / 1642.8 | 2043.6 / 710.2 / 1404.4 | 2043.6 / 626.9 / 1087.9 |
| 237 | 2042.1 / -484.1 / 2309.3* | 2042.7 / -146.0 / 1887.3 | 2043.3 / 151.5 / 1372.8 |

Peak at 150 m and 700 kN is 2043.6 µε. Grid range is 2042.7–2309.3 µε.

## Inputs and limits

These sensitivity cases combine published pipe data and open regression inputs.

- [Karabaić et al., JMSE (2024)](https://www.mdpi.com/2077-1312/12/1/156),
  Tables 1, 4, 7, 9 and 10 supply the mass conversion, tension step,
  large and small pipe properties, common steel, 400 m and 882.9 kN.
  Section 4.4 confirms 406.4 mm despite the conflicting inch label.
  The paper optimizes individual supports, trim and draft. Its results
  cannot establish agreement for a single circular arc.
- [TGS, Installation Techniques](https://www.referencebook.iasp.tgscloud.net/02_Pipeline_Systems/content/ch08_Installation_Techniques.html),
  Table 8.1 supplies the 508 mm row, the depths 150 and 237 m and 279 kN
  horizontal force. For that row only, T = H + wh gives 475.148 kN.
  Recovering H checks balance because it already entered T. TGS does
  not give the stinger or steel law. The common steel and arc apply here too.
- [Ivić et al., Engineering Review (2014)](https://hrcak.srce.hr/en/126869),
  §5, p. 232 supplies the lower search bound of 444.8 kN.
  The stern and stinger have different radii. The finite exit angle is
  missing. No open case with all matching inputs and independent results
  was established.
- [ILS regression cases](../../../tests/installation/ils/test_parts.py)
  supply the horizontal waterline entry, radius, exit angle and 700 kN.
  [Open S-lay example](../../../examples/workflows/slay-ils-screening/input.yml)
  supplies 120 m and 600 kN. [Open J-lay example](../../../examples/workflows/jlay-pipelay/input.yml)
  supplies the deepwater depth and tension, the illustrative bending cap
  and the pipe and coating inputs for the weight test.
  The cap is applied here across the pipe for the search demonstration.
  No code allowable is inferred.

Static 2D, flat bed, continuous frictionless stinger with the ILS rounded
nose, no current or vessel motion. The beam neglects pressure, ovalisation,
axial interaction in bending and load history. Penalties are numerical
settings. Check local contact, material limits and project criteria separately.

## Continual improvement

Obtain a matching open circular-stinger benchmark with measured strain and
documented seabed response.
