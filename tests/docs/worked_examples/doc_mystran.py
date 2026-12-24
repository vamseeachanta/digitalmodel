"""Worked examples of src/digitalmodel/solvers/mystran/docs/cantilever-bar-example.md, run on the current code (#5416)."""

from digitalmodel.solvers.mystran import MystranChain

DOCUMENT = "src/digitalmodel/solvers/mystran/docs/cantilever-bar-example.md"


def cases():
    f = MystranChain.cantilever_tip_deflection
    i2 = 0.05 * 0.1**3 / 12
    i1 = 0.1 * 0.05**3 / 12
    return [
        {"label": "I1 m4", "stated": 1 / 960000, "computed": i1, "tolerance": 1e-18},
        {"label": "I2 m4", "stated": 1 / 240000, "computed": i2, "tolerance": 1e-18},
        {
            "label": "delta_z tall mm",
            "stated": 0.381,
            "computed": f(1000.0, 1.0, 210e9, i2) * 1000,
            "tolerance": 0.0005,
        },
        {
            "label": "delta_z swapped (I2=1/960000) mm",
            "stated": 1.524,
            "computed": f(1000.0, 1.0, 210e9, i1) * 1000,
            "tolerance": 0.0005,
        },
        {
            "label": "delta_z square mm",
            "stated": 0.190,
            "computed": f(1000.0, 1.0, 210e9, 0.1**4 / 12) * 1000,
            "tolerance": 0.0005,
        },
        {
            "label": "ratio swapped/tall",
            "stated": 4.0,
            "computed": f(1000.0, 1.0, 210e9, i1) / f(1000.0, 1.0, 210e9, i2),
            "tolerance": 0.05,
        },
    ]
