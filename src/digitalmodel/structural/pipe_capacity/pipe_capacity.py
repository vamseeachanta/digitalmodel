"""Pipe capacity analysis entry point and orchestration."""

from __future__ import annotations

from typing import Any

from digitalmodel.common.workflow_inputs import inputs_not_used

# Reader imports
from digitalmodel.structural.pipe_capacity.common.pipe_components import PipeComponents

pipe_comps = PipeComponents()


class PipeCapacity:
    def __init__(self) -> None:
        pass

    def router(self, cfg: dict) -> dict:
        # Record supplied inputs before the evaluation populates defaults.
        not_used = _inputs_not_used(cfg)

        pipe_comps.evaluate_pipe_capacity(cfg)

        cfg.setdefault(cfg.get("basename", "pipe_capacity"), {})["inputs_not_used"] = not_used
        return cfg


# Inputs that no burst, collapse or propagation route of custom/PipeCapacity.py
# reads (#5415). Each route reads DesignFactors[code][load condition], the pipe
# geometry and grade, and the Design pressures of the load condition.
_NOT_READ = {
    ("General",): {
        "Water Depth": "not read: the capacity routes use the Design pressures only",
        "Design_Life": "not read: no pipe capacity route is time dependent",
    },
    ("Fatigue",): {
        "serviceLife": "not read: the pipe capacity workflow makes no fatigue check",
    },
    ("Manufacturing",): {
        "Weld_Factor": "not read: the weld factor is read from <pipe>.Material.WeldFactor",
    },
}
_DESIGN_NOT_READ = {
    "Torsion": "not read: no routed capacity check includes a torsion term",
    "Water_Depth": "not read: the external pressure is taken from ExternalPressure",
}
_DERATING_REASON = "the selected capacity checks do not use the temperature factor"
_VON_MISES_REASON = (
    "read only by the API RP 16Q-2017 von Mises burst check, which no "
    "internal_pressure load condition of this pipe selects"
)
_WELD_REASON = (
    "read only by the ASME B31 and 30 CFR Part 250 burst checks, which no "
    "internal_pressure load condition of this pipe selects"
)
_LOAD_CONDITIONS = ("internal_pressure", "external_pressure", "collapse_propagation")


def _routes(cfg: dict, pipe_flag: str) -> set[tuple[str, str]]:
    """(load condition, code) pairs evaluated for ``pipe_flag``."""
    pairs = set()
    for condition in cfg.get("Design") or []:
        load = (condition.get("Load Condition") or {}).get(pipe_flag)
        for codes in condition.get("Code") or []:
            if isinstance(codes, dict) and codes.get(pipe_flag) is not None:
                pairs.add((load, codes[pipe_flag]))
    return pairs


def _inputs_not_used(cfg: dict[str, Any]) -> list[dict[str, str]]:
    """Supplied inputs that the evaluated capacity routes do not read (#5415)."""
    not_used = []
    for path, reasons in _NOT_READ.items():
        not_used += inputs_not_used(".".join(path), cfg.get(path[0]), reasons)

    pipes = [flag for flag in ("Outer_Pipe", "Inner_Pipe") if cfg.get(flag) is not None]
    routes = {flag: _routes(cfg, flag) for flag in pipes}
    for flag in pipes:
        burst_codes = [code for load, code in routes[flag] if load == "internal_pressure"]
        if not any("ASME B31" in c or "30 CFR Part 250" in c for c in burst_codes):
            not_used += inputs_not_used(
                f"{flag}.Material", cfg[flag].get("Material"), {"WeldFactor": _WELD_REASON}
            )

    for index, condition in enumerate(cfg.get("Design") or []):
        where = f"Design[{index}]"
        not_used += inputs_not_used(where, condition, _DESIGN_NOT_READ)
        burst_codes = [
            str(codes.get(flag)) for flag in pipes for codes in condition.get("Code") or []
            if (condition.get("Load Condition") or {}).get(flag) == "internal_pressure"
        ]
        if not any("B31.8" in code for code in burst_codes):
            not_used += inputs_not_used(where, condition, {"Temperature": _DERATING_REASON})
        if not any("ASME B31" in code or "30 CFR Part 250" in code for code in burst_codes):
            not_used += inputs_not_used(
                f"{where}.Material", condition.get("Material"),
                {"temperature_derating": _DERATING_REASON},
            )
        von_mises = any(
            (condition.get("Load Condition") or {}).get(flag) == "internal_pressure"
            and "API RP 16Q-2017" in str(codes.get(flag))
            for flag in pipes
            for codes in condition.get("Code") or []
            if isinstance(codes, dict)
        )
        if not von_mises:
            not_used += inputs_not_used(
                where, condition, {"BendingMoment": _VON_MISES_REASON,
                                   "AxialForce": _VON_MISES_REASON}
            )

    evaluated = set().union(*routes.values()) if routes else set()
    for code, factors in (cfg.get("DesignFactors") or {}).items():
        if not isinstance(factors, dict) or "DNV" in str(code).upper():
            continue
        unused_loads = {
            load: f"not read: no {load} load condition is evaluated with {code}"
            for load in _LOAD_CONDITIONS
            if (load, code) not in evaluated
        }
        not_used += inputs_not_used(f"DesignFactors.{code}", factors, unused_loads)
        if "API STD 2RD-2013" in str(code) and (("internal_pressure", code) in evaluated):
            internal = factors.get("internal_pressure") or {}
            k, named = internal.get("k"), internal.get("k_basis")
            if isinstance(k, dict) and named in k:
                reason = f"not read: k_basis selects the {named} row"
                not_used += inputs_not_used(
                    f"DesignFactors.{code}.internal_pressure.k", k,
                    {row: reason for row in k if row != named},
                )
    return not_used
