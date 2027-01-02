"""Print the method note or render one caller-supplied rig move as Markdown."""

import argparse
import json
from dataclasses import fields

from digitalmodel.geotechnical.spudcan import LayeredProfile, SoilLayer
from digitalmodel.marine_ops.jackup_rig_move import (
    Leg,
    MoveSheet,
    Rack,
    Weight,
    hull_elevation_cd_m,
    jackup_rig_move,
    rack_phase,
)
from digitalmodel.marine_ops.preload_tide import HarmonicTide, preload_window


def calculate(case: dict) -> MoveSheet:
    """Map the JSON field names directly to the calculation types."""

    def leg(data):
        soil = data["profile"]
        layers = tuple(SoilLayer(**row) for row in soil["layers"])
        profile = LayeredProfile(**{**soil, "layers": layers})
        return Leg(**{**data, "profile": profile, "rack": Rack(**data["rack"])})

    if not isinstance(case["ballast"], list):
        raise TypeError("ballast must be a JSON array of weights; use [] for no ballast")
    tide = case["tide"]
    return jackup_rig_move(
        **{
            **case,
            "legs": [leg(row) for row in case["legs"]],
            "operating": Weight(**case["operating"]),
            "ballast": [Weight(**row) for row in case["ballast"]],
            "tide": HarmonicTide(**tide) if isinstance(tide, dict) else tide,
        }
    )


def render(sheet: MoveSheet) -> str:
    """One sheet including missing evidence and signed margins."""

    def number(value):
        return "not established" if value is None else f"{value:.9g}"

    def table(headings, rows):
        lines.append("| " + " | ".join(headings) + " |")
        lines.append("|" + "---|" * len(headings))
        for row in rows:
            lines.append(
                "| "
                + " | ".join(item if isinstance(item, str) else number(item) for item in row)
                + " |"
            )
        lines.append("")

    tide = sheet.tide
    lines = [
        "# Jack-up rig move",
        "",
        "Planning arithmetic only. No site-specific assessment or move procedure.",
        "CD is chart datum. Elevations rise from CD. Tip depths increase below mudline.",
        "",
    ]
    for state, contact in (
        ("Still water", sheet.still_water_contact),
        ("Preload", sheet.preload_contact),
    ):
        if not contact:
            lines.append(f"**{state} loses contact. Signed reactions are diagnostic only.**")
    if tide.min_gap_m < 0:
        lines.append(
            "**The fixed hull immerses during the tide record. Elevated reactions exclude buoyancy.**"
        )
    for row in sheet.legs:
        if row.support_gap:
            lines.append(f"- {row.name} preload penetration not established ({row.support_gap}).")
        if row.punch_through:
            lines.append(
                f"- {row.name} reaches a capacity drop. Dynamic arrest is not established."
            )
        if row.rack.margin_mm is None:
            lines.append(f"- {row.name} rack comparison not established (manual limit missing).")
        elif row.rack.margin_mm < 0:
            lines.append(f"- {row.name} exceeds the supplied manual rack limit.")
    lines.extend(["", "## Leg reactions and contact", ""])
    table(
        [
            "Leg",
            "Contact (h)",
            "Lower to touch (m)",
            "Still water (kN)",
            "Preload (kN)",
            "Preload less still water (kN)",
            "Reaches drop",
        ],
        [
            (
                r.name,
                r.contact_hour,
                r.lowering_to_contact_m,
                r.still_water_kn,
                r.preload_kn,
                r.still_water_margin_kn,
                {None: "not established", True: "yes", False: "no"}[r.punch_through],
            )
            for r in sheet.legs
        ],
    )
    lines.extend(["## Levels in metres", ""])
    table(
        ["Leg", "Stage", "Tide CD", "Hull underside CD", "Gap", "Tip depth", "Hull to tip", "Mark"],
        [
            (
                r.name,
                label,
                s.tide_cd_m,
                s.hull_cd_m,
                s.gap_m,
                s.penetration_m,
                s.below_hull_to_tip_m,
                s.mark_m,
            )
            for r in sheet.legs
            for label, s in r.stages.items()
        ],
    )
    lines.extend(["## Rack phase", ""])
    table(
        [
            "Leg",
            "Spread (mm)",
            "Tilt (deg)",
            "Guide offset (mm)",
            "Manual limit (mm)",
            "Remaining (mm)",
        ],
        [
            (
                r.name,
                r.rack.difference_mm,
                r.rack.inclination_deg,
                r.rack.guide_offset_mm,
                r.rack.manual_limit_mm,
                r.rack.margin_mm,
            )
            for r in sheet.legs
        ],
    )
    low, high = sheet.gap_limits_m
    windows = ", ".join(f"[{number(a)}, {number(b)}]" for a, b in tide.fixed_windows_h)
    lines.extend(
        [
            "## Preload tide",
            "",
            f"Fixed-hull gap spans {number(tide.min_gap_m)} to {number(tide.max_gap_m)} m. "
            f"Limits are {number(low)} to {number(high)} m.",
            f"Windows in hours from the input epoch are {windows or 'empty'}.",
            "",
            "Tracking alternative with positive travel upward. Jacking feasibility is not established.",
            "",
        ]
    )
    if tide.moves:
        table(
            ["From (h)", "To (h)", "Travel (m)", "End hull CD (m)"],
            [(m.start_h, m.end_h, m.travel_m, m.end_hull_cd_m) for m in tide.moves],
        )
    else:
        lines.append("No tide correction required.")
    lines.extend(
        [
            "",
            "## Continual improvement",
            "",
            "Compare the static support and tilt estimates with surveyed leg histories.",
        ]
    )
    return "\n".join(lines)


def method() -> str:
    """Reproduce the public datum check without supplying missing rig inputs."""
    base = "https://jack-up.citystgeorges.ac.uk/wp-content/uploads/2025/09/Jackup-"
    deck, depth, published = 40, 10, 30  # Hunt et al., PDF p. 4
    hull = hull_elevation_cd_m(deck, depth)
    # Algebraic identities on unit axes only. No project limits or site data.
    ramp = preload_window([(0, 0), (1, 1)], 1, 1 / 2, 1)
    end = ramp.fixed_windows_h[0][1]
    rack = rack_phase(Rack([(0, 0, -1), (1, 0, 0), (0, 1, 0)], 1, None))

    def names(cls):
        return ", ".join(f"`{f.name}`" for f in fields(cls))

    return f"""# Jack-up rig move sheet

Use the fixed-hull windows to identify when the requested preload clearance holds.
The sheet provides planning arithmetic only. It cannot establish site suitability,
brace capacity or permission to jack. It is neither a site-specific assessment nor a move procedure.

## Open check and gaps

| Case | This tool | Reference | Difference |
|---|---:|---:|---:|
| Culzean minimum hull underside above LAT | {hull:g} m | {published:g} m | {hull - published:g} m |
| Unit ramp, window end (hand) | {end:g} h | 0.5 h | {end - 1 / 2:g} h |
| Unit triangle, rack spread (hand) | {rack.difference_mm:g} mm | 1 mm | {rack.difference_mm - 1:g} mm |

[Hunt et al., PDF p. 4]({base}2017-16.pdf#page=4) give the weather deck
elevation of the Culzean wellhead platform ({deck} m above lowest astronomical
tide), which the jack-up cantilever has to clear, and an assumed "typical" hull
depth ({depth} m). Subtract depth from deck elevation. This checks the vertical datum conversion
exactly. The paper's LAT clearance differs in definition from a gap above moving water.

The hand checks are mathematical identities. On a unit ramp the gap is
1 − t, reaching half its starting value at t = 0.5. On the unit triangle,
readings of −1, 0 and 0 mm span 1 mm. These checks supply no operating limits.

A complete public comparison is **not established**. The reviewed sources do not
give coincident leg marks, chord readings, rig manual limits, ballast centres,
local soil profiles and a tide record for the same move. No manual threshold,
site tide or project load is supplied here.

## Run

From the repository root with digitalmodel on the Python path, run
`python scripts/reusable/jackup_move_sheet.py < move.json` for a Markdown sheet.
Run with `--method` to reproduce this page. The JSON object follows the keyword
arguments of `digitalmodel.marine_ops.jackup_rig_move.jackup_rig_move`.

- Supply `legs` in support order. Each of the three objects contains {names(Leg)}.
  Plan positions are horizontal pairs in metres. Use a single chart datum (CD)
  and a level hull. Depth is positive below CD, elevations positive up.
  The optional `lowering_history` takes [hour, tide in m CD, mark in m] rows
  with `contact_tide_cd_m` set to null. Otherwise supply the contact tide.
  The current mark is the starting reference for the lowering distance.
- Each `profile` uses the existing [layered curve](../geotechnical/jackup-layered-penetration.md).
  Give `layers` from mudline down and the method inputs for the soil model.
  Each layer uses {names(SoilLayer)} with the strength appropriate to the soil.
- Each `rack` contains {names(Rack)}. Use three noncollinear chord triples
  (plan x and y in m, corresponding tooth elevation in mm on a common datum).
  Enter the applicable manual spread limit or null to leave the comparison open.
- Supply `operating` and a `ballast` array of added weights. Each has {names(Weight)}.
  The `ballast` value must be a JSON array. Write `[]` for no added ballast.
  Use effective elevated weights and a common plan origin with the supports.
- Supply `draft_m`, `draft_tide_cd_m`, `zero_gap_tide_cd_m`, `preload_hull_cd_m`,
  `min_gap_m`, `max_gap_m`, `final_tide_cd_m` and `final_gap_m`.
  For `tide` supply increasing [hour, elevation in m CD] pairs in one time
  frame or a harmonic object with {names(HarmonicTide)}.

## Reading the sheet

[Jack, Hoyle and Hunt, PDF p. 7]({base}2021-18.pdf#page=7) identify the move
measurements and the link between load and penetration. The calculations below
use level-hull geometry and vertical equilibrium.

- Contact has zero tip penetration at the contact tide less draft. The draft
  stage uses its own tide less draft. At zero gap the hull underside is at the tide.
  Preload uses the specified fixed elevation at the start of the record.
  Final elevation equals final tide plus final gap. Each gap equals hull minus tide.
- Add chart depth, hull elevation and tip penetration for vertical hull-to-tip
  length. Subtract the tip-to-bearing distance and add the flush calibration
  to read the mark. Positive deployment increases marks. Contact mark minus
  current mark gives remaining lowering at the stated contact tide. Clock time
  requires a lowering history. Linearly interpolate the first zero of contact
  mark minus recorded mark, including tide change over the same interval.
  The record must bracket contact; a recorded mark equal to the contact mark
  to rounding (1e-9 relative) is contact at that row. Supply draft and zero-gap tip depths individually.
  Give final tip depth or explicitly select `"retain_preload"`.
- For each elevated weight state solve ΣR = ΣW, ΣxR = ΣxW and ΣyR = ΣyW.
  Margin is ballasted minus operating reaction on the same leg. This compares
  the two loads discussed on [conference slide 14]({base}2023-20Rev.pdf#page=14)
  without applying a design factor. A negative margin means preload falls short
  of that operating reaction. A difference within rounding of the reactions
  (1e-9 relative to the largest) reads as zero. Neither weight state includes hull buoyancy.
- Read the first static support from full bearing engagement through the
  investigated tip limit, retaining the capacity-drop flag. The tip offset
  is already included. For the uniform-clay hand check the existing model uses
  pressure 6.34 times undrained strength plus effective overburden
  ([Hu et al., PDF p. 4, equation 5]({base}2015-11.pdf#page=4), uniform reference
  factor). A missing crossing leaves penetration unresolved. Partial engagement,
  dynamic arrest and settlement after preload are outside this model.
  Where the initial resistance already exceeds demand, the reported depth
  is the full-engagement boundary. Shallower support is unresolved.
  If the first crossing is shallower than an earlier supplied penetration,
  the sheet leaves the preload depth open because load history is missing.
  It then re-reads the capacity-drop flag on the curve below that earlier
  penetration. At or below the profile base the flag is not established.
- The largest rack phase difference is the reading range. Subtract it from the
  manual limit; a range equal to the limit to rounding (1e-9 relative) has zero
  margin. Fit a plane through the readings using the two independent chord
  differences. With elevations converted to metres, gradient magnitude is the
  tangent of apparent inclination. Multiply by vertical hull-to-guide separation
  for relative lateral offset. Distortion can mimic tilt. Absolute guide contact
  and brace stress are not established.
- Intersect tide with the closed band from hull minus maximum gap to hull minus
  minimum gap. A tide level whose gap equals a limit to rounding (1e-9 relative
  to the largest hull, gap or tide magnitude) lies on that limit. Interpolate linearly between table entries. For the harmonic,
  split the cosine at each extremum and invert by arccosine. A point window has
  no duration. The separate tracking calculation holds position until a limit
  binds, then follows that boundary. A starting correction is due before the
  record. Add cumulative travel to preload lengths and marks at unchanged tip
  depths. Rate, waves, surge, trim and equipment restrictions remain unresolved.

## Continual improvement

Validate the combined sheet against an openly released, time-aligned move record
with surveyed tip offsets and an applicable manual limit."""


def marine_inventory() -> str:
    """Regenerate marine counts and line numbers using the reviewed classifications.

    Takes no input. Reads the checked-in inventory below this repository and
    works from any current directory and without the repository root on the path.
    """
    import contextlib
    import sys
    from pathlib import Path

    here = Path(__file__).resolve().parent
    if str(here) not in sys.path:
        sys.path.insert(0, str(here))
    import refresh_registers

    package = "src/digitalmodel/marine_ops"
    note = Path(package) / "docs/method-inventory.md"
    with contextlib.chdir(here.parents[1]):
        _, _, rows = refresh_registers.table(
            note.read_text(encoding="utf-8"), "Direct definitions", "File"
        )
        definitions = {}
        for line in rows.splitlines():
            file, symbol, _, *classification = [
                cell.strip().strip("`") for cell in line.strip("|").split("|")
            ]
            definitions[f"{file}:{symbol}"] = classification
        review = json.dumps({"package": package, "definitions": definitions})
        return refresh_registers.inventory(None, review, None)[note]

if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    group = parser.add_mutually_exclusive_group()
    group.add_argument("--method", action="store_true", help="print the reproducible method note")
    group.add_argument(
        "--inventory", action="store_true", help="print the refreshed marine inventory"
    )
    args = parser.parse_args()
    if args.method:
        print(method())
    elif args.inventory:
        print(marine_inventory(), end="")
    else:
        import sys

        print(render(calculate(json.load(sys.stdin))))
