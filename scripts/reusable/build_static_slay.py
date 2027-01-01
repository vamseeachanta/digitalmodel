"""Rebuild the static S-lay checks and depth/tension lookup from open examples."""

import argparse
import math
from pathlib import Path
from time import perf_counter

import numpy as np

from digitalmodel.installation.pipelay.ils.model import SlayCase, SlayModel
from digitalmodel.installation.pipelay.static_slay import (
    PipeSection,
    minimum_lay_tension,
    static_slay,
    strain_lookup,
)

OUTPUT = Path(__file__).resolve().parents[2] / "docs/domains/pipelay/static-slay.md"
# Karabaić et al. Tables 1, 4, 7, 9, 10 and §4.4. Table 1 converts tf to kN.
G = 9.81
STEEL = dict(smys_pa=450e6, youngs_modulus_pa=210e9, hardening_exponent=None)
# Steel OD (m), wall (m), net submerged mass (kg/m). Middle pipe from TGS 8.1.
PIPES = ((0.4064, 0.0254, 108), (0.508, 0.0238, 84.366), (0.8128, 0.0222, 188))
# Open regression geometry, tests/installation/ils/test_parts.py
ARC = dict(firing_line_height_m=0, stinger_radius_m=200, stinger_exit_angle_deg=60)
LIMIT = 0.002  # examples/workflows/jlay-pipelay/input.yml, illustration only
STEP_N = 5 * G * 1000
TOL_N = 100  # numerical search resolution


def pipe(index):
    d, t, net = PIPES[index]
    return dict(
        section=PipeSection(d, t, **STEEL), submerged_weight_n_per_m=net * G, **ARC
    )


def deep_check():
    """Small-slope stiffened-catenary layer, s measured uphill from first contact.

    Linearizing EI*theta'' = H*theta - (w*s + R0) and differentiating gives
    EI*k'' - H*k = -w. Match k(0)=0 and k(infinity)=w/H. See also
    tests/pipelay/test_jlay_stiffened_catenary_check.py.
    """
    args = dict(
        **pipe(1), water_depth_m=1500, tension_n=2624.9e3, seabed_stiffness_n_per_m2=2e9
    )
    result = static_slay(**args)
    model = SlayModel(SlayCase(**args))
    mesh, state = model.solve()
    td = np.flatnonzero(state.y <= 0)[0]
    s_td = np.interp(0, -state.y[td - 1 : td + 1], mesh.s[td - 1 : td + 1])
    a = model.line.catenary_parameter_m
    lam = model.bending_length
    far = args["section"].outer_diameter_m / (2 * a)
    rows = []
    for n in (1, 2, 3):
        strain = np.interp(s_td - n * lam, mesh.s, model.strains(state))
        rows.append((n, strain, far * (1 - math.exp(-n))))
    return result, lam, a, rows


def convergence():
    for stiffness in (2e7, 2e8, 2e9):
        for fine in (1.0, 0.5, 0.25):
            yield (
                fine,
                stiffness,
                static_slay(
                    **pipe(0),
                    water_depth_m=400,
                    tension_n=600e3,
                    fine_m=fine,
                    coarse_m=8 * fine,
                    stinger_stiffness_n_per_m2=stiffness,
                ),
            )


def comparison(name, value, reference):
    return f"| {name} | {value:.3f} | {reference:.3f} | {value - reference:+.3f} |"


def render():
    case = dict(**pipe(0), water_depth_m=400)
    answer = minimum_lay_tension(
        **case,
        strain_limit=LIMIT,
        lower_n=444.8e3,
        upper_n=882.9e3,
        step_n=STEP_N,
        tolerance_n=TOL_N,
    )
    below = static_slay(**case, tension_n=answer.top_tension_n - TOL_N)
    base = static_slay(**case, tension_n=600e3)
    deep, lam, a, checks = deep_check()
    horizontal = 279e3  # TGS Table 8.1
    top = horizontal + 237 * pipe(1)["submerged_weight_n_per_m"]
    tgs = static_slay(**pipe(1), water_depth_m=237, tension_n=top)
    doc = f"""# Plain pipe static S-lay

The first passing tension in the example search is **{answer.top_tension_n / 1000:.3f} kN**.
Peak bending strain is {answer.peak_strain * 100:.5f}% against the illustrative
{LIMIT * 100:g}% cap. At {(answer.top_tension_n - TOL_N) / 1000:.3f} kN it is {below.peak_strain * 100:.5f}%.
{answer.warnings[0]} Mesh sensitivity limits the precision of this threshold.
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
            submerged_weight_n_per_m=108 * {G:g}, firing_line_height_m=0,
            stinger_radius_m=200, stinger_exit_angle_deg=60)
result = static_slay(**case, water_depth_m=400, tension_n=600e3)
first = minimum_lay_tension(**case, water_depth_m=400, strain_limit={LIMIT},
                            lower_n=444800, upper_n=882900, step_n={STEP_N:g},
                            tolerance_n={TOL_N})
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

## Example at {base.top_tension_n / 1000:g} kN

| Station | Bending strain (%) | Moment (kN m) |
|---|---:|---:|
| Overbend | {base.overbend_strain * 100:.5f} | {base.overbend_moment_nm / 1000:.2f} |
| Tip | {base.tip_strain * 100:.5f} | {base.tip_moment_nm / 1000:.2f} |
| Sagbend | {base.sagbend_strain * 100:.5f} | {base.sagbend_moment_nm / 1000:.2f} |

Peak hogging and sagging strains are magnitudes. Moments and the strain
vertically over the geometric tip are positive in sagging. The last node with
positive `BeamState.stinger_contact` gives the departure tangent
({base.departure_angle_deg:.2f}° down). The combined `contact` also includes
deck and seabed reactions, which enter the force balance separately.
Deformed chord lengths from lift-off to the interpolated seabed crossing sum
to {base.suspended_length_m:.2f} m. Touchdown is {base.touchdown_distance_m:.2f} m
horizontally from the arc origin. Bottom axial tension is {base.bottom_tension_n / 1000:.2f} kN.

## Analytical and equilibrium checks

| Case | This solver | Reference | Difference |
|---|---:|---:|---:|
{comparison("Deep bottom tension (kN)", deep.bottom_tension_n / 1000, (2624.9e3 - 1500 * G * PIPES[1][2]) / 1000)}
{chr(10).join(comparison(f"Deep strain at {n}λ (µε)", v * 1e6, ref * 1e6) for n, v, ref in checks)}
{comparison("TGS horizontal balance (kN)", tgs.bottom_tension_n / 1000, horizontal / 1000)}

Differences use unrounded values. The deep check uses the 508 mm pipe at 1500 m and 2624.9 kN with a stiff
bed penalty of 2e9 N/m². With horizontal tension H = T − wh, submerged
weight w and drop h, a = H/w = {a:.2f} m and λ = √(EI/H) = {lam:.2f} m.
For small slope near touchdown, differentiating moment equilibrium gives
EI κ″ − H κ = −w. Zero curvature at a rigid bed and matching to w/H
up the span give ε(s) = D/(2a) (1 − exp(−s/λ)). The finite bed compliance
and discrete first contact matter most close to touchdown.
See the [independent derivation](../../../tests/pipelay/test_jlay_stiffened_catenary_check.py).

For the example at {base.top_tension_n / 1000:g} kN, summing external forces
and moments about the first node gives ΔFx = {base.imbalance_x_n:.5f} N,
ΔFy = {base.imbalance_y_n:.5f} N and ΔM = {base.imbalance_moment_nm:.4f} N m.
The reactions include the deck constraint couple and seabed anchor.
Regression bounds are 1 N per force component and 100 N m for this case.
The deep check allows 3% for layer strains and 0.1% for bottom tension.
The mesh and contact sweep allows 2% relative to the finest, stiffest run.
These are numerical checks for the stated cases only.

## Mesh and contact sensitivity

| Fine / coarse controls (m) | Arc penalty (N/m²) | Overbend (µε) | Tip (µε) | Sagbend (µε) |
|---|---:|---:|---:|---:|"""
    lines = [doc]
    for f, k, row in convergence():
        lines.append(
            f"| {f:g} / {8 * f:g} | {k:.0e} | {row.overbend_strain * 1e6:.2f} | "
            f"{row.tip_strain * 1e6:.2f} | {row.sagbend_strain * 1e6:.2f} |"
        )
    lines.append("""
All runs in this sweep are at 400 m and 600 kN with the bed penalty at 2e5 N/m². The graded mesh refines
around the nose. Moving contact between nodes makes convergence nonmonotonic.

## Depth and lay tension

Each cell gives overbend / signed tip / sagbend in microstrain.
An asterisk flags elastic bending stress above SMYS.
""")
    for i, (d, t, net) in enumerate(PIPES):
        grid = strain_lookup(
            **pipe(i),
            water_depth_m=150,
            tension_n=700e3,
            depths_m=[120, 237],
            tensions_n=[600e3, 882900],
        )
        lines.extend(
            [
                f"### {d * 1000:g} mm OD × {t * 1000:.3f} mm wall, {net:g} kg/m submerged",
                "",
                "| Depth (m) | 600 kN | 700 kN | 882.9 kN |",
                "|---|---:|---:|---:|",
            ]
        )
        for depth in (120, 150, 237):
            cells = []
            for tension in (600e3, 700e3, 882900):
                r = grid.rows[depth, tension]
                flag = "*" if any("SMYS" in w for w in r.warnings) else ""
                cells.append(
                    f"{r.overbend_strain * 1e6:.1f} / {r.tip_strain * 1e6:.1f} / "
                    f"{r.sagbend_strain * 1e6:.1f}{flag}"
                )
            lines.append(f"| {depth} | " + " | ".join(cells) + " |")
        lines.append(
            f"\nPeak at 150 m and 700 kN is {grid.rows[150, 700e3].peak_strain * 1e6:.1f} µε. "
            f"Grid range is {grid.minimum_strain * 1e6:.1f}–{grid.maximum_strain * 1e6:.1f} µε.\n"
        )
    lines.append(f"""## Inputs and limits

These sensitivity cases combine published pipe data and open regression inputs.

- [Karabaić et al., JMSE (2024)](https://www.mdpi.com/2077-1312/12/1/156),
  Tables 1, 4, 7, 9 and 10 supply the mass conversion, tension step,
  large and small pipe properties, common steel, 400 m and 882.9 kN.
  Section 4.4 confirms 406.4 mm despite the conflicting inch label.
  The paper optimizes individual supports, trim and draft. Its results
  cannot establish agreement for a single circular arc.
- [TGS, Installation Techniques](https://www.referencebook.iasp.tgscloud.net/02_Pipeline_Systems/content/ch08_Installation_Techniques.html),
  Table 8.1 supplies the 508 mm row, the depths 150 and 237 m and 279 kN
  horizontal force. For that row only, T = H + wh gives {top / 1000:.3f} kN.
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
documented seabed response.""")
    return "\n".join(lines) + "\n"


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--check", action="store_true")
    args = parser.parse_args()
    start = perf_counter()
    static_slay(**pipe(0), water_depth_m=400, tension_n=600e3)
    print(f"Single beam case after imports: {perf_counter() - start:.4f} s")
    page = render()
    if args.check:
        if OUTPUT.read_text(encoding="utf-8") != page:
            raise SystemExit(
                "Static S-lay page differs. Regenerate and review the values."
            )
    else:
        OUTPUT.write_text(page, encoding="utf-8")
