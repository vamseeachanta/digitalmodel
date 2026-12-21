"""Worked examples of docs/domains/asset-integrity/fe-crack-screen.md, run on the current code (#5416)."""

# Doc: docs/domains/asset-integrity/fe-crack-screen.md
import copy
from digitalmodel.asset_integrity.assessment.fe_crack_screen import assess_fe_crack
from digitalmodel.asset_integrity.assessment.fe_crack_growth import growth_life

DOCUMENT = "docs/domains/asset-integrity/fe-crack-screen.md"


LAW = {
    "c": 1e-10,
    "m": 2.0,
    "threshold": 2.0,
    "e_ratio": 1.0,
    "threshold_rule": "unchanged",
    "basis": "Artificial Paris parameters; not material data",
}
INPUTS = {
    "basis": "Artificial hand calculation; not engineering data",
    "k_mat_mpa_sqrt_m": 100.0,
    "yield_mpa": 200.0,
    "lr_max": 1.5,
    "envelope": [[0.0, 1.0], [1.0, 0.5], [1.5, 0.0]],
    "envelope_basis": "Artificial piecewise-linear envelope; not API 579",
    "secondary_factor": 2.0,
    "secondary_basis": "Artificial V factor, not code-derived",
    "states": [
        {
            "a_m": 0.001,
            "k_primary": 20.0,
            "k_secondary": 5.0,
            "k_residual": 5.0,
            "reference_mpa": 100.0,
            "delta_k": 10.0,
        },
        {
            "a_m": 0.002,
            "k_primary": 30.0,
            "k_secondary": 5.0,
            "k_residual": 5.0,
            "reference_mpa": 150.0,
            "delta_k": 10.0,
        },
    ],
    "growth": dict(LAW),
    "delta_k_multipliers": [0.8, 1.2],
}


def cases():
    out = []
    g = growth_life([[0.001, 5.0], [0.002, 2.0]], dict(LAW))
    out.append(
        dict(
            label="L77 threshold-at-final-depth cycles",
            stated=1000000.0,
            computed=g["cycles"],
            tolerance=0.05,
        )
    )
    out.append(
        dict(
            label="L77 threshold-at-final-depth cycles_to_arrest",
            stated=1000000.0,
            computed=g["cycles_to_arrest"],
            tolerance=0.05,
        )
    )
    r = assess_fe_crack(copy.deepcopy(INPUTS))
    s = r["states"][-1]
    out += [
        dict(
            label="L149 screen",
            stated="INSIDE_SUPPLIED_ENVELOPE",
            computed=r["screen"],
            tolerance=0,
        ),
        dict(label="L150 passes", stated=False, computed=r["passes"], tolerance=0),
        dict(
            label="L151 growth cycles",
            stated=100000.0,
            computed=r["growth"]["cycles"],
            tolerance=0.05,
        ),
        dict(label="L159 final Lr", stated=0.75, computed=s["lr"], tolerance=0.005),
        dict(label="L160 final Kr", stated=0.5, computed=s["kr"], tolerance=0.05),
        dict(label="L161 f(Lr)", stated=0.625, computed=s["f_lr"], tolerance=0.0005),
    ]
    hi = copy.deepcopy(INPUTS)
    hi["states"][-1]["k_residual"] = 15.0
    rh = assess_fe_crack(hi)
    out.append(
        dict(
            label="L163 residual 15 Kr",
            stated=0.7,
            computed=rh["states"][-1]["kr"],
            tolerance=0.05,
        )
    )
    out.append(
        dict(
            label="L163 residual 15 inside",
            stated=False,
            computed=rh["states"][-1]["inside"],
            tolerance=0,
        )
    )
    out.append(
        dict(
            label="L164 constant DeltaK cycles",
            stated=100000.0,
            computed=r["growth"]["cycles"],
            tolerance=0.05,
        )
    )
    out.append(
        dict(
            label="L165 sensitivity x0.8 cycles",
            stated=156250.0,
            computed=r["sensitivities"][0]["cycles"],
            tolerance=0.05,
        )
    )
    out.append(
        dict(
            label="L165 sensitivity x1.2 cycles",
            stated=69444.4,
            computed=r["sensitivities"][1]["cycles"],
            tolerance=0.05,
        )
    )
    return out
