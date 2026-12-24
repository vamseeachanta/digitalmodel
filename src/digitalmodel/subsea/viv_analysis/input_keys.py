"""Tubular member VIV inputs the screen does not read (#5415).

Called by the engine route after ``VIVAnalysis.router``; viv_analysis.py and
viv_tubular_members.py are part of the viv-analysis atlas basis and are left
unchanged.
"""

from __future__ import annotations

from typing import Any

from digitalmodel.common.workflow_inputs import inputs_not_used

# The natural frequencies use E, I and the weights of PipeProperties; the
# vortex-shedding frequencies use the external fluid, Nominal_OD and the current.
_NOT_READ = "not read by the tubular member VIV screen"
_BLOCK_NOT_USED = {
    "inputs": {
        "seawater_density": (
            "not read: the added mass uses crossection[0].external_fluid.density"
        ),
    },
    "pipeline": {
        "length": "not read: the natural frequencies are evaluated for each span_length",
    },
}
_CROSSECTION_NOT_USED = {"WeldFactor": _NOT_READ, "Manufacturing": _NOT_READ}
_CLAMPED_REASON = "read only when modes.analysis.clamped_clamped is true"


def tubular_inputs_not_used(cfg: dict[str, Any]) -> list[dict[str, str]]:
    """Entries ``{"input", "reason"}`` for supplied inputs the screen does not read."""
    not_used = []
    for block, reasons in _BLOCK_NOT_USED.items():
        not_used += inputs_not_used(block, cfg.get(block), reasons)
    for index, section in enumerate((cfg.get("pipeline") or {}).get("crossection") or []):
        where = f"pipeline.crossection[{index}]"
        not_used += inputs_not_used(where, section, _CROSSECTION_NOT_USED)
        pressure = ((section or {}).get("external_fluid") or {}).get("pressure")
        not_used += inputs_not_used(
            f"{where}.external_fluid.pressure", pressure, {"reference_depth": _NOT_READ}
        )
    modes = cfg.get("modes") or {}
    if (modes.get("analysis") or {}).get("clamped_clamped") is not True:
        not_used += inputs_not_used(
            "modes.eigen_values", modes.get("eigen_values"), {"clamped": _CLAMPED_REASON}
        )
    return not_used
