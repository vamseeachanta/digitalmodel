"""Rebuild the hull steel calculation page and its section drawing."""

from math import pi
from pathlib import Path

import numpy as np

from digitalmodel.hydrodynamics.hull_library import barge_structure as bs
from digitalmodel.naval_architecture.hull_fixtures import box_mesh, wigley_mesh
from digitalmodel.naval_architecture.hull_steel_weight import (
    Allowances,
    Scantling,
    hull_steel_weight,
)
from digitalmodel.naval_architecture.mesh_geometry import CANONICAL_AXES
from digitalmodel.naval_architecture.mesh_validation import TriMesh

DOCS = Path(__file__).resolve().parents[2] / "docs/domains/ship-design"
# Existing analytic fixture, test_barge_structure.base(), not an as-built vessel.
BOX = bs.BargeInput(60, 15, 4, 2.5, frame_spacing_m=2.4, longitudinal_spacing_mm=600)
L, B, D, T = BOX.length_m, BOX.beam_m, BOX.depth_m, BOX.draft_m
RHO = bs.STEEL_DENSITY_T_M3
PAPER = (
    "https://shipweight.com/wp-content/uploads/2024/04/SAWE%202010%20-%20Paper%203505"
    "%20Early%20Stage%20Weight%20and%20CoG%20Estimation%20using%20Parametric%20Formulas"
    "%20and%20Regression%20on%20Historical%20Data.pdf#page=11"
)
DANUBE = (
    "https://wwfeu.awsassets.panda.org/downloads/"
    "iww_danube_ship_design___final___december_2009.pdf#page=114"
)


def run(arrays, length, bottom, side, deck, **cuts):
    mesh = TriMesh(*arrays, units="m", axes=CANONICAL_AXES)
    return hull_steel_weight(
        mesh,
        x_ap_m=-length / 2,
        density_t_m3=RHO,
        frame_spacing_m=BOX.frame_spacing_m,
        allowances=Allowances(0, 0, 0),
        bottom=bottom,
        side=side,
        deck=deck,
        **cuts,
    )


def box_checks():
    ref = bs.estimate(BOX)
    t = ref.plates_mm
    skin = run(
        box_mesh(L, B, D), L, *(Scantling(t[k], 0) for k in ("bottom", "side", "deck"))
    )
    hand = (
        RHO / 1000 * (L * B * (t["bottom"] + t["deck"]) + 2 * (L + B) * D * t["side"])
    )

    # Independently assemble volumes from member lengths and unrounded sections.
    _, _, geometry = bs.framing(BOX, t, max(1, ref.hull_girder["deck_k_exact"]))
    nb, nd, ns, nl, nt, rings = bs._counts(BOX)

    def volume(member, length):
        return length * bs.section_area_cm2(geometry[member]) / 1e4

    def framed(plate, surface, *members):
        return Scantling(t[plate], 1000 * sum(members) / surface)

    bottom = framed(
        "bottom",
        L * B,
        volume("bottom_longitudinal", nb * L),
        volume("bottom_transverse", rings * B),
    )
    deck = framed(
        "deck",
        L * B,
        volume("deck_longitudinal", nd * L),
        volume("deck_transverse", rings * B),
    )
    end = volume("transverse_bulkhead_stiffener", nb * D)
    side = framed(
        "side",
        2 * (L + B) * D,
        2 * end,
        volume("side_longitudinal", 2 * ns * L),
        volume("side_transverse", 2 * rings * D),
    )
    longitudinal = framed(
        "bulkhead",
        L * D,
        volume("bulkhead_stiffener", nl * L),
        volume("long_bulkhead_web", rings * D),
    )
    ordinary = framed("bulkhead", B * D, end)
    collision = framed(
        "collision_bulkhead", B * D, volume("collision_bulkhead_stiffener", nb * D)
    )
    # Equal subdivisions exercise the cuts. A box has identical areas at all stations.
    stations = np.linspace(-L / 2, L / 2, nt)[1:-1]
    offsets = np.linspace(-B / 2, B / 2, BOX.n_long_bulkheads + 2)[1:-1]
    full = run(
        box_mesh(L, B, D),
        L,
        bottom,
        side,
        deck,
        longitudinal_bulkheads=[(y, longitudinal) for y in offsets],
        transverse_bulkheads=[
            (x, collision if x == stations[-1] else ordinary) for x in stations
        ],
    )
    return ref, skin, hand, full


def cylinder(n, t):
    """Inscribed vertical prism, diameter and height from the box fixture."""
    r = B / 2
    a = np.arange(n) * 2 * pi / n
    ring = np.column_stack((r * np.cos(a), r * np.sin(a), np.zeros(n)))
    vertices = np.vstack((ring, ring + [0, 0, D], [0, 0, 0], [0, 0, D]))
    faces = []
    for i in range(n):
        j = (i + 1) % n
        faces.extend(
            [(2 * n, j, i), (2 * n + 1, n + i, n + j), (i, j, n + j), (i, n + j, n + i)]
        )
    result = run(
        (vertices, faces), B, *(Scantling(t[k], 0) for k in ("bottom", "side", "deck"))
    )
    exact = pi * r * RHO / 1000 * (r * (t["bottom"] + t["deck"]) + 2 * D * t["side"])
    return result, exact


def coaster_spread():
    """Watson and Gilfillan, SAWE paper 3505, p. 11, formula 1 and table 3."""
    # Rectangular solid at every draft, no houses or full-width erections.
    e = L * (B + T) + 0.85 * (D - T) * L
    if not 1000 < e < 2000:
        raise ValueError("outside the published coaster range")
    cb_at_08d = 1.0
    factor = e**1.36 * (1 + 0.5 * (cb_at_08d - 0.70))
    return e, 0.027 * factor, 0.032 * factor


def report():
    barge, skin, hand, full = box_checks()
    t = barge.plates_mm
    refinement = []
    for n in (16, 32, 64, 128, 256):
        result, exact = cylinder(n, t)
        mass = result.total.weight_t
        refinement.append(f"| {n} | {mass:.5f} | {exact:.5f} | {mass - exact:+.5f} |")
    plate = Scantling(t["bulkhead"], 0)
    wigley = run(
        wigley_mesh(L, B, T, depth=D),
        L,
        *(Scantling(t[k], 0) for k in ("bottom", "side", "deck")),
        decks=[(T, plate)],
        transverse_bulkheads=[(0, plate)],
        longitudinal_bulkheads=[(0, plate)],
    )
    mid = wigley.by_type["transverse_bulkhead"].area_m2
    mid_exact = B * (D - T / 3)
    e, low, high = coaster_spread()
    structural = full.total.weight_t
    steel = structural * bs.MINOR_STEEL_FACTOR
    breakdown = "\n".join(
        f"| {kind.replace('_', ' ')} | {row.area_m2:.2f} | {row.weight_t:.3f} | "
        f"{row.lcg_m:.3f} | {row.tcg_m:.3f} | {row.vcg_m:.3f} |"
        for kind, row in (*full.by_type.items(), ("total", full.total))
    )
    return (
        f"""# Hull steel from a closed surface

Use this take-off to budget structural steel from supplied scantlings. Strength
and agreement with a built vessel are **not established**. Add outfit, machinery
and superstructure separately in the weight register.

| Case | This tool | Reference | Difference |
|---|---:|---:|---:|
| Box skin, hand calculation (t) | {skin.total.weight_t:.4f} | {hand:.4f} | {skin.total.weight_t - hand:.4f} |
| Framed box, barge_structure structural (t) | {structural:.5f} | {barge.weights_t["structural"]:.2f} | {structural - barge.weights_t["structural"]:+.5f} |
| Cylinder, {n} sides (t) | {mass:.5f} | {exact:.5f} | {mass - exact:+.5f} |
| Wigley midship plate (m²) | {mid:.5f} | {mid_exact:.5f} | {mid - mid_exact:+.5f} |
| Box plus minor steel, coaster regression (t) | {steel:.2f} | {low:.2f}–{high:.2f} | {steel - low:+.2f} vs lower end |

Differences subtract the reference before rounding for display. The barge
module rounds its structural row to hundredths of a tonne. The regression
compares different vessel classes.

## Inputs and scope

The analytic cases reuse `base()` in `tests/hydrodynamics/hull_library/test_barge_structure.py`.
The box measures {L} × {B} × {D} m at {T} m draft. Frame spacing is {BOX.frame_spacing_m} m
and longitudinal spacing is {BOX.longitudinal_spacing_mm:.3f} mm. The existing barge estimator
supplies steel density {RHO} t/m³, bottom {t["bottom"]:.3f} mm, sides and ends {t["side"]:.3f} mm
and deck {t["deck"]:.3f} mm. These are software fixtures, with no claim about a particular vessel.
The hand check multiplies each rectangle's area by thickness and density.

For the framed box the script divides member volumes from the barge sections
and counts by their plate areas. End stiffeners belong to the side zone.
Internal cuts divide the box equally, with the collision plate at the forwardmost
cut. Locations are immaterial to this mass comparison. The barge method offsets
angle centroids from the plating, so the comparison does not establish VCG.
Openings, brackets and welds are zero for the structural comparison.

| Framed box | Area (m²) | Mass (t) | LCG (m) | TCG (m) | VCG (m) |
|---|---:|---:|---:|---:|---:|
{breakdown}

Centres use the aft end, centreline and baseline as datums. The collision plate
is {t["collision_bulkhead"]:.3f} mm thick and the other bulkheads are {t["bulkhead"]:.3f} mm thick.
The longitudinal centre depends on the test layout. The barge estimator
provides counts without as-built stations.

## Mesh refinement

| Sides | This tool (t) | Exact (t) | Difference (t) |
|---:|---:|---:|---:|
{chr(10).join(refinement)}

The vertical cylinder has diameter equal to box beam and height equal to box
depth. Each end has area πr² and the side has area 2πrD. Only the polygon
resolution varies. The shell thicknesses stay fixed.

![Wigley section and deck plan](hull-steel-weight.svg)

The Wigley fixture uses the box dimensions and draft. The orange cuts follow
the waterline, centreline and midship plane. Integrating the parabolic breadth
below draft and the constant breadth above gives midship area B(D − T/3).

## External evidence

[Aasen and Bjørhovde, SAWE paper 3505 (2010), p. 11, formula 1 and table 3]({PAPER}) gives the Watson and
Gilfillan regression. With no erections or houses, E = L(B + T) + 0.85L(D − T) = {e:g} and the box block coefficient at 0.8D is unity. The coaster range
1000 < E < 2000 gives K = 0.027–0.032 in K E^1.36 [1 + 0.5(Cb − 0.70)].
The table has no barge row. Only this comparison adds the existing barge
module's combined minor steel allowance of {bs.MINOR_STEEL_FACTOR - 1:.0%} to structural mass.
The spread is neither an uncertainty interval nor a pass criterion.

[WWF, Danube ship design study (2009), pp. 112–114, weight chart]({DANUBE}) reports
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
""",
        wigley.svg,
    )


if __name__ == "__main__":
    page, drawing = report()
    (DOCS / "hull-steel-weight.md").write_text(page, encoding="utf-8")
    (DOCS / "hull-steel-weight.svg").write_text(drawing + "\n", encoding="utf-8")
