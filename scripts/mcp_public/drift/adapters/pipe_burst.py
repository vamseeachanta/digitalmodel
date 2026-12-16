import digitalmodel.subsea.pipeline.pipeline_pressure  # noqa: F401  (circular import: must load first)
from digitalmodel.subsea.pipeline.pipeline_pressure_workflow import api_burst_pressure
from digitalmodel.subsea.pipeline.pipeline_pressure import PipeMaterial


def run(a):
    d, t = a["outside_diameter_m"], a["wall_thickness_m"]
    p = api_burst_pressure(d, t, PipeMaterial("x", a["smys_mpa"], a["smts_mpa"]))
    # glue: d_over_t and form restate the branch condition in the function
    return {
        "burst_pressure_mpa": p,
        "d_over_t": d / t,
        "form": "thick_wall" if d / t <= 15 else "thin_wall",
    }
