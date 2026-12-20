"""Worked examples of src/digitalmodel/structural/parachute/docs/worked-synthetic-canopy-drag.md, run on the current code (#5416)."""

from digitalmodel.structural.parachute.parachute_drag import calculate_drag_force

DOCUMENT = "src/digitalmodel/structural/parachute/docs/worked-synthetic-canopy-drag.md"


def cases():
    out = []
    for v, n, l in ((40.0, 475.3, 106.9), (60.0, 1069.5, 240.4)):
        r = calculate_drag_force(
            speed_mph=v, chute_diameter_ft=5.0, cd=1.1, cx=1.25, rho=0.0023
        )
        out += [
            dict(
                label=f"{v} mph force_n", stated=n, computed=r.force_n, tolerance=0.05
            ),
            dict(
                label=f"{v} mph force_lbs",
                stated=l,
                computed=r.force_lbs,
                tolerance=0.05,
            ),
        ]
    return out
