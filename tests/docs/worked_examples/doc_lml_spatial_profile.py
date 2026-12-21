"""Worked examples of docs/domains/asset-integrity/lml-spatial-profile-audit.md, run on the current code (#5416)."""

# Doc: docs/domains/asset-integrity/lml-spatial-profile-audit.md
import pandas as pd
from digitalmodel.asset_integrity.common.API579_components import API579_components

DOCUMENT = "docs/domains/asset-integrity/lml-spatial-profile-audit.md"


STATED = [  # (doc line, start, end, start_coord, end_coord, length, area, mean_wall printed 1 dp)
    (68, 0, 1, 5, 7, 2, 8, 4.0),
    (69, 0, 2, 5, 12, 7, 48, 6.9),
    (70, 1, 2, 7, 12, 5, 40, 8.0),
]


def cases():
    out = []
    grid = pd.DataFrame([[2, 8], [9, 6], [10, 12]], index=[5, 7, 12])
    iv = API579_components({}).LMLLevel2Intervals(grid)
    out.append(
        dict(label="L66 interval count", stated=3, computed=len(iv), tolerance=0)
    )
    for (ln, s, e, sc, ec, L, A, mw), r in zip(STATED, iv):
        out.append(
            dict(
                label=f"L{ln} positions",
                stated=(s, e),
                computed=(r["start_position"], r["end_position"]),
                tolerance=0,
            )
        )
        out.append(
            dict(
                label=f"L{ln} coords",
                stated=(sc, ec),
                computed=(r["start_coordinate"], r["end_coordinate"]),
                tolerance=0,
            )
        )
        out.append(
            dict(label=f"L{ln} length", stated=L, computed=r["length"], tolerance=1e-9)
        )
        out.append(
            dict(label=f"L{ln} area", stated=A, computed=r["area"], tolerance=1e-9)
        )
        out.append(
            dict(
                label=f"L{ln} mean wall",
                stated=mw,
                computed=r["mean_wall"],
                tolerance=0.05,
            )
        )
    for ln, g, mw in [(85, [2, 2, 10], 4.0), (85, [2, 10, 2], 6.0)]:
        r = API579_components({}).LMLLevel2Intervals(
            pd.DataFrame([[x] for x in g], index=[0, 1, 2])
        )[1]
        out.append(
            dict(
                label=f"L{ln} complete mean {g} unit pitch",
                stated=mw,
                computed=r["mean_wall"],
                tolerance=0.05,
            )
        )
    return out
