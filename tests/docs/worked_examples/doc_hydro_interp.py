"""Worked examples of docs/examples/hydro-coefficient-interpolation.md, run on the current code (#5416)."""

import numpy as np
from digitalmodel.orcawave.hydro_coefficients import (
    HydroMatrix6x6,
    interpolate_matrix_at_frequency,
)

DOCUMENT = "docs/examples/hydro-coefficient-interpolation.md"


def cases():
    C = np.array(
        [
            [100 * i if i == j else 10 * min(i, j) + max(i, j) for j in range(1, 7)]
            for i in range(1, 7)
        ],
        float,
    )
    S = np.array(
        [
            [2 * i if i == j else min(i, j) - max(i, j) for j in range(1, 7)]
            for i in range(1, 7)
        ],
        float,
    )
    mats = [
        HydroMatrix6x6(frequency_rad_s=w, values=(C + w * S).tolist())
        for w in (1.0, 3.0, 5.0)
    ]
    table = {
        1.0: (102.0, 11.0, 22.0),
        2.0: (104.0, 6.0, 21.0),
        3.0: (106.0, 1.0, 20.0),
        4.5: (109.0, -6.5, 18.5),
        5.0: (110.0, -9.0, 18.0),
    }
    out = []
    for w, (a, b, c) in table.items():
        M = interpolate_matrix_at_frequency(mats, w)
        out += [
            dict(label=f"w={w} M11", stated=a, computed=float(M[0, 0]), tolerance=0.05),
            dict(label=f"w={w} M16", stated=b, computed=float(M[0, 5]), tolerance=0.05),
            dict(label=f"w={w} M61", stated=b, computed=float(M[5, 0]), tolerance=0.05),
            dict(label=f"w={w} M23", stated=c, computed=float(M[1, 2]), tolerance=0.05),
        ]
    return out
