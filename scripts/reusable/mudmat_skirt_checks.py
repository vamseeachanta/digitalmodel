"""Reproduce the NAVFAC skirt component checks, preserving printed precision."""

from math import radians, sin

from digitalmodel.geotechnical.mudmat_skirts import (
    Clay,
    Layout,
    Profile,
    Sand,
    installation,
    overturning,
    sliding,
)

# Same boundary units as tests/geotechnical/test_mudmat_published_checks.py.
FT = 0.3048
LB = 4.4482216e-3
SAND_WEIGHT_LBF = 74_900  # p. 4-48
PSF = LB / FT**2
PCF = LB / FT**3
HANDBOOK = "https://apps.dtic.mil/sti/pdfs/ADA556807.pdf"


def comparisons():
    # Problem 1, pp. 4-40 to 4-43 and 4-46, including the Step 18 design shear.
    clay = Profile(Clay(28 * PCF, 144 * PSF, 45 * PCF))
    demand = (1.5 * 18180 + 83360 * sin(radians(5))) * LB
    slide = sliding(
        span_m=13 * FT,
        cross_m=13 * FT,
        depth_m=1.3 * FT,
        profile=clay,
        internal_normal=7 - 2,
        normal_kn=67500 * LB,
        horizontal_kn=demand,
    )
    edge = overturning(13 * FT, 13 * FT, 67500 * LB, 104320 * LB * FT)
    # Problem 2, pp. 4-48 to 4-52. Bare rough interface from p. 4-28
    # is unused for penetration. Critical strength is printed on p. 4-51.
    sand = Profile(Sand(60 * PCF, 35, 35 - 5, 3560 * PSF))
    layout = Layout(15 * FT, 15 * FT, 1.5 * FT, 0.1 * FT, 0, 0)
    drive = installation(layout, sand, SAND_WEIGHT_LBF * LB)
    return [
        ("Sand penetration, p. 4-52 (lbf)", drive["peak_kn"] / LB, 31030, 2),
        ("Clay sliding, p. 4-41 (lbf)", slide["sliding_kn"] / LB, 40080, 2),
        (
            "Clay passive force per key, p. 4-46 (lbf)",
            slide["keys"]["passive_per_key_kn"] / LB,
            6163,
            2,
        ),
        ("Clay keys including edges, p. 4-46", slide["keys"]["required_keys"], 7, 0),
        ("Clay key spacing, p. 4-46 (ft)", slide["keys"]["spacing_m"] / FT, 2.17, 4),
        ("Eccentricity, p. 4-43 (ft)", edge["eccentricity_m"] / FT, 1.55, 4),
        ("First lift eccentricity, p. 4-43 (ft)", edge["kern_m"] / FT, 2.17, 4),
    ]


def render():
    rows = []
    checks = comparisons()
    seated = "reaches" if checks[0][1] <= SAND_WEIGHT_LBF else "does not reach"
    for case, value, reference, places in checks:
        delta = value - reference
        diff = f"{delta:+,.{places}f}" if delta else "0"
        rows.append(f"| {case} | {value:,.{places}f} | {reference:,} | {diff} |")
    table = "\n".join(rows)
    return f"""# Skirted mudmat checks

The sand example {seated} full embedment under its submerged weight of {SAND_WEIGHT_LBF:,} lbf.
The clay example needs {checks[3][1]} keys in the load direction. Clay penetration is
**not established** because Problem 1 gives no wall thickness or embedment force.
Screening result. Verify with a qualified engineer before use.

| Case | This tool | Reference | Difference |
| --- | ---: | ---: | ---: |
{table}

Differences subtract the printed value from the calculation before rounding.
These component checks reproduce [NAVFAC, Handbook for Marine Geotechnical
Engineering, SP-2209-OCN (2012)]({HANDBOOK}), pp. 4-40–46 and 4-48–52.
The tests allow 5 lbf on the rounded totals, 0.5 lbf per key and 0.005 ft on lengths. They require
an exact key count. The handbook carries rounded intermediate factors.

**Citations are assumed.** The publisher's copy at DTIC refused automated
access (HTTP 403) when this page was reviewed. The page numbers, equation numbers,
worked-example inputs and printed values on this page and in the module are
therefore unconfirmed against the publisher's copy. This includes the cohesive
increment (p. 4-26, Eq. 4-32), the narrow-footing bearing equations with
N-gamma and the crushing cap (pp. 4-17–24, Eqs. 4-15 to 4-28), wall friction
in sand and sensitivity of unity (p. 4-32), the bare interface angle (p. 4-28),
the key count and spacing floors (pp. 4-30–32), bearing with uplift
(pp. 4-15–16) and Problems 1 and 2 (pp. 4-40–52). A person should check them
in a browser before the values are relied on.

## Use the screen

Call `digitalmodel.geotechnical.mudmat_skirts.skirted_mudmat` with an equal-depth
`Layout`, `low` and `high` soil profiles, submerged installation weight and
independent `Load` cases along B and L. Use m, kN, kNm, kPa, kN/m³ and degrees.
Each profile takes 1 or 2 layers. Supply clay strength at the layer top and its
gradient, or sand friction, bare interface angle and strength at critical confinement.
Supply any cyclic degradation in the properties. There is no settlement calculation.

```python
from digitalmodel.geotechnical.mudmat_skirts import Layout, Load, skirted_mudmat

result = skirted_mudmat(
    layout=Layout(width_b_m, length_l_m, target_m, thickness_m, internal_normal_b, internal_normal_l),
    low=low_profile, high=high_profile, submerged_weight_kn=weight_kn,
    along_b=Load(vertical_b_kn, horizontal_b_kn, mudline_moment_b_knm),
    along_l=Load(vertical_l_kn, horizontal_l_kn, mudline_moment_l_knm),
    depths_m=sample_depths_m,
)
```

Supply external operating loads excluding plug weight. Positive horizontal
load adds to the signed moment. Internal counts exclude perimeter walls.
Use `Profile(top)` or `Profile(top, interface_m, lower)` with `Clay` or `Sand`
layers. Add `bare_pressure_limit_kpa` and `tip_pressure_limit_kpa` as profile
keywords when known. The pressure limits should account for underlying layers
and the operating load combination.

Read `result["cases"][soil][variant]` for `bare` and `skirted`. Check installation before
using the B and L results, which assume the base is seated. The bare case has
no penetration demand. The `gain` entry subtracts bare capacity from skirted
capacity for each direction. A missing limit or failed plug check leaves the
affected gain unset. Compare `governing_installation` with `governing_holding`.
The highest resistance governs installation. The largest holding utilisation
governs at target depth unless a missing check prevents a decision.

## Method and limits

- **Installation** uses the narrow footing on pp. 4-17–24 and 4-32, as in
  Step 10 on p. 4-52. The equivalent length is the union of the tip areas divided
  by thickness. Wall shear acts on all exposed faces. Clay uses intact strength
  averaged over 0.7 wall widths below the tip. Sand uses the full friction angle
  and the crushing correction. The layered extension integrates wall stress
  and surcharge piecewise and treats each tip layer as locally continuous.
  It ignores punching through a thin layer. The curve includes both limits
  at a crossed interface. For installation, a target exactly on a boundary
  uses the upper side.
  The peak shortfall divided by the clear cell area is an equivalent pressure.
  Seal integrity, seepage, piping, heave, cavitation and structural limits
  need separate checks.
- **Sliding** uses pure translation on the full footprint. The bare comparison
  uses the existing zero-moment base model. At depth, soil shear acts at the
  tips. Clay adds the cohesive increment on p. 4-26. Sand subtracts active
  pressure from passive pressure using reciprocal Rankine coefficients, extending
  the passive-only example on pp. 4-27–32. Internal walls add no external thrust.
  The key check uses design demand divided by passive force per key plus 1
  edge key (pp. 4-30–32). The spacing floor is 1 skirt depth in clay and 2 in
  sand, using the material below the plane. When a layer interface lies at
  or below the tips, a second plane on top of the lower layer is also checked:
  its base uses the lower layer's top strength (or friction angle), and its
  skirt thrust integrates over the full depth to the interface. Soil between
  the tips and that interface adds no friction weight. The weaker plane
  governs. The keys end at the tips, so the key check, with its spacing floor
  at the tip depth, must pass for each tip material but is not repeated on a
  deeper plane. The bare mat checks the same interface plane, with no key
  check. A spacing equal to the floor within a relative 1e-9 passes. Sand
  base friction counts plug weight only when internal walls normal to the load
  act as shear keys; perimeter-only skirts get no plug credit. If the count or
  spacing fails, only the conditional block value is shown. The demand check
  does not prove full plug rigidity.
- **Overturning** uses a level bed. Translate the signed mudline moment by
  adding horizontal load times skirt depth. Include submerged plug weight over
  clear cells. The short-term suction input defaults to 0 kPa and adds centered
  clamping over those cells only for overturning. Supply it only if maintained
  through the allowed rotation. First lift occurs at eccentricity span/6 under
  linear pressure. With a gross pressure limit, also check peak compression.
  With uplift allowed, use the effective contact width required to carry the
  normal force at that limit (pp. 4-15–16). Without a pressure limit, the pivot
  at span/2 is only a geometric bound. The moment carried after lift is **not
  established**. Supply both profile pressure limits before using `allow_uplift=True`.

The handbook checks isolate components. The sloping examples supply their own
resolved loads. They do not validate the combined level-bed calculation, layered
extension, suction response or post-lift capacity. Simultaneous biaxial loading,
torsion and coupled bearing and sliding failure are outside this screen.

Regenerate from the repository root in the project environment with
`python scripts/reusable/mudmat_skirt_checks.py > docs/domains/geotechnical/mudmat-skirts.md`.

## Continual improvement

Seek instrumented rectangular skirt tests with measured installation force,
plug motion, cell pressure and moment through uplift.
"""


if __name__ == "__main__":
    print(render(), end="")
