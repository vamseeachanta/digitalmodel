"""Worked examples of src/digitalmodel/subsea/catenary_riser/README.md, run on the current code (#5416)."""

# Doc: src/digitalmodel/subsea/catenary_riser/README.md
from digitalmodel.subsea.catenary_riser.workflow import (
    SimpleCatenaryRequest,
    analyze_simple,
)
from digitalmodel.subsea.catenary_riser import models as M

DOCUMENT = "src/digitalmodel/subsea/catenary_riser/README.md"


def cases():
    o = analyze_simple(
        SimpleCatenaryRequest(
            diameter=0.1, thickness=0.01, length=10.0, water_depth=3.0, offset=4.0
        )
    )
    return [
        dict(
            label="L145 analyze_simple span top_tension_N",
            stated=1096.13,
            computed=o.presentation["results"]["top_tension_N"],
            tolerance=0.005,
        ),
        dict(
            label="L145 unrounded top tension N",
            stated=1096.13,
            computed=o.result.top_tension,
            tolerance=0.005,
        ),
        dict(
            label="L182 X65 yield MPa",
            stated=448,
            computed=M.STEEL_API_5L_X65.yield_strength,
            tolerance=0,
        ),
        dict(
            label="L183 X70 yield MPa",
            stated=483,
            computed=M.STEEL_API_5L_X70.yield_strength,
            tolerance=0,
        ),
        dict(
            label="L189 seawater kg/m3",
            stated=1025,
            computed=M.SEAWATER.density,
            tolerance=0,
        ),
        dict(
            label="L190 production oil kg/m3",
            stated=850,
            computed=M.PRODUCTION_OIL.density,
            tolerance=0,
        ),
        dict(
            label="L191 drilling mud kg/m3",
            stated=1200,
            computed=M.DRILLING_MUD.density,
            tolerance=0,
        ),
        dict(label="L192 air kg/m3", stated=1.225, computed=M.AIR.density, tolerance=0),
    ]
