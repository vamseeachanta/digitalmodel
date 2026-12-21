"""Worked examples of docs/reports/modules/passing_ship/README.md, run on the current code (#5416)."""

from digitalmodel.hydrodynamics.passing_ship.formulations import s1_function, ds1_dx

DOCUMENT = "docs/reports/modules/passing_ship/README.md"


def cases():
    out = []
    for x, s, d in zip((-2, -1, 0, 1, 2), (0, 0.75, 1, 0.75, 0), (1, 0.5, 0, -0.5, -1)):
        out.append(
            {
                "label": f"S1({x}) L=4",
                "stated": s,
                "computed": s1_function(float(x), 4.0),
                "tolerance": 1e-12,
            }
        )
        out.append(
            {
                "label": f"dS1/dx({x}) L=4",
                "stated": d,
                "computed": ds1_dx(float(x), 4.0),
                "tolerance": 1e-12,
            }
        )
    return out
