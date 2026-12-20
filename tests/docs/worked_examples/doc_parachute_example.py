"""Worked examples of docs/roadmaps/structural-parachute-example.md, run on the current code (#5416)."""

# docs/roadmaps/structural-parachute-example.md lines 46-76, 94-98.
from digitalmodel.structural.parachute.parachute_drag import calculate_drag_force

DOCUMENT = "docs/roadmaps/structural-parachute-example.md"


def cases():
    inputs = dict(
        chute_diameter_ft=18.0 * 0.0254 / 0.3048, cd=0.75, cx=1.0, rho=1.22 / 515.3788
    )
    v = 3.0 / 0.44704
    b = calculate_drag_force(speed_mph=v, **inputs)
    f = calculate_drag_force(speed_mph=2 * v, **inputs)
    t = 0.05
    out = []
    for tag, r, mph, fps, lbf, n in (
        ("baseline", b, 6.7, 9.8, 0.2, 0.7),
        ("doubled", f, 13.4, 19.7, 0.6, 2.7),
    ):
        out += [
            dict(
                label=f"{tag} speed mph", stated=mph, computed=r.speed_mph, tolerance=t
            ),
            dict(
                label=f"{tag} speed ft/s", stated=fps, computed=r.speed_fps, tolerance=t
            ),
            dict(
                label=f"{tag} area ft2",
                stated=1.8,
                computed=r.chute_area_ft2,
                tolerance=t,
            ),
            dict(
                label=f"{tag} drag lbf", stated=lbf, computed=r.force_lbs, tolerance=t
            ),
            dict(label=f"{tag} drag N", stated=n, computed=r.force_n, tolerance=t),
        ]
    out.append(
        dict(
            label="force ratio",
            stated=4.0,
            computed=f.force_lbs / b.force_lbs,
            tolerance=t,
        )
    )
    return out
