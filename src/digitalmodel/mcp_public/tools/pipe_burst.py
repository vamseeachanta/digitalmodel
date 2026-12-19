"""pipe_burst: digitalmodel api_burst_pressure (API RP 1111 4.3.1)."""

from __future__ import annotations

import math

from digitalmodel.mcp_public.tools._common import RefusedInput, load_spec
from digitalmodel.subsea.pipeline.pipeline_pressure import PipeMaterial
from digitalmodel.subsea.pipeline.pipeline_pressure_workflow import api_burst_pressure

SPEC = load_spec("pipe_burst")


def cross_check(args: dict) -> str | None:
    if args["outside_diameter_m"] <= 2 * args["wall_thickness_m"]:
        return "outside_diameter_m must exceed twice wall_thickness_m"
    if args["smts_mpa"] < args["smys_mpa"]:
        return "smts_mpa must be at least smys_mpa"
    return None


def compute(args: dict) -> dict:
    d, t = args["outside_diameter_m"], args["wall_thickness_m"]
    pressure = api_burst_pressure(
        d, t, PipeMaterial("input", args["smys_mpa"], args["smts_mpa"])
    )
    ratio = d / t
    if not math.isfinite(ratio) or not math.isfinite(pressure) or pressure <= 0:
        raise RefusedInput(
            "D/t or burst pressure falls outside the numeric range of this screen"
        )
    # d_over_t and form restate the branch condition inside api_burst_pressure.
    return {
        "result": {
            "burst_pressure_mpa": pressure,
            "d_over_t": ratio,
            "form": "thick_wall" if ratio <= 15.0 else "thin_wall",
        },
        "warnings": [],
    }
