"""Worked examples of docs/domains/asset-integrity/b31g-validation-2026-06-27.md, run on the current code (#5416)."""

# Doc: docs/domains/asset-integrity/b31g-validation-2026-06-27.md
from digitalmodel.asset_integrity.corroded_pipe import (
    modified_b31g,
    b31g_original,
    b31g_original_allowable_length,
)

DOCUMENT = "docs/domains/asset-integrity/b31g-validation-2026-06-27.md"


def cases():
    out = []
    m = modified_b31g(30.0, 0.375, 0.15, 8.0, 52000.0)
    o = b31g_original(30.0, 0.375, 0.15, 8.0, 52000.0)
    out += [
        dict(
            label="L19 Mod B31G Folias M",
            stated=2.112,
            computed=m.folias_factor,
            tolerance=0.0005,
        ),
        dict(
            label="L19 Mod B31G A/A0",
            stated=0.340,
            computed=m.area_ratio,
            tolerance=0.0005,
        ),
        dict(
            label="L19 Mod B31G Pf psi",
            stated=1219,
            computed=m.failure_pressure_psi,
            tolerance=0.5,
        ),
        dict(
            label="L20 Orig B31G Folias M",
            stated=2.356,
            computed=o.folias_factor,
            tolerance=0.0005,
        ),
        dict(
            label="L20 Orig B31G A/A0",
            stated=0.267,
            computed=o.area_ratio,
            tolerance=0.0005,
        ),
        dict(
            label="L20 Orig B31G Pf psi",
            stated=1183,
            computed=o.failure_pressure_psi,
            tolerance=0.5,
        ),
    ]
    for line, d, t, L in [
        (35, 0.10, 0.5, 9.48),
        (36, 0.15, 0.5, 4.72),
        (37, 0.25, 0.625, 3.76),
        (38, 0.10, 0.219, 1.93),
        (39, 0.05, 0.5, 14.17),
        (40, 0.04, 0.344, 11.75),
        (41, 0.50, 0.625, 1.78),
    ]:
        out.append(
            dict(
                label=f"L{line} allowable length D=20 d={d} t={t}",
                stated=L,
                computed=b31g_original_allowable_length(20.0, t, d),
                tolerance=0.005,
            )
        )
    out.append(
        dict(
            label="L43 d/t>0.8 returns 0",
            stated=0.0,
            computed=b31g_original_allowable_length(20.0, 0.5, 0.45),
            tolerance=0,
        )
    )
    return out
