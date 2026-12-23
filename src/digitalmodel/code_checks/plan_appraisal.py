"""Packet-driven independent plan-appraisal runner (issue #5825, slice 1).

Recomputes unity checks from a structured appraisal packet, compares them with
the utilisation ratios a submitter declared, and reports the governing failure
mode. Slice 1 covers rigid-pipeline pressure containment and external-pressure
collapse through :mod:`digitalmodel.code_checks.dnv_os_f101`. Other codes are
rejected (fail closed) until their slices land.

Packet (consistent units, e.g. mm / MPa)::

    {"code": "DNV-ST-F101",
     "pipe": {"diameter", "t", "SMYS", "Fu", "E",
              optional "ovality", "poisson_ratio", "alpha_fab"},
     "load_cases": [{"name", "internal_pressure", "external_pressure",
                     optional "min_internal_pressure" (p_min for collapse,
                     default 0), optional "resistance_factor"
                     (gamma_m * gamma_SC, default 1),
                     optional "submitted": {check_name: ratio}}],
     optional "tolerance": relative discrepancy limit, default 0.01}

Capacities are the characteristic resistances of ``dnv_os_f101``; the caller
supplies the combined resistance factor. Clause numbers follow that module and
are assumed pending verification against the licensed text.
"""

from __future__ import annotations

import math
from numbers import Real
from typing import Any

from digitalmodel.code_checks.dnv_os_f101 import (
    collapse_pressure,
    pressure_containment_resistance,
)

SUPPORTED_CODES = ("DNV-ST-F101", "DNV-OS-F101")
_REFERENCES = {
    "pressure_containment": "DNV-OS-F101 (2013) Sec.5 D, pressure containment",
    "collapse": "DNV-OS-F101 (2013) Sec.5 D401, external-pressure collapse",
}


def _number(value: Any, name: str, *, positive: bool = False) -> float:
    if isinstance(value, bool) or not isinstance(value, Real):
        raise ValueError(f"{name} must be a real number, got {value!r}")
    number = float(value)
    if not math.isfinite(number):
        raise ValueError(f"{name} must be finite, got {value!r}")
    if positive and number <= 0.0:
        raise ValueError(f"{name} must be positive, got {value!r}")
    return number


def _field(block: dict, key: str, where: str, **kwargs: Any) -> float:
    if key not in block:
        raise ValueError(f"{where} is missing required field {key!r}")
    return _number(block[key], f"{where}.{key}", **kwargs)


def _row(case, check, demand, capacity, factor, submitted, tol) -> dict[str, Any]:
    utilization = factor * demand / capacity
    declared = delta = discrepancy = None
    if submitted is not None:
        declared = _number(submitted, f"{case}.submitted.{check}")
        delta = declared - utilization
        discrepancy = abs(delta) > tol * max(abs(utilization), 1e-12)
    return dict(case=case, check=check, demand=demand, capacity=capacity,
                utilization=utilization, passes=utilization <= 1.0,
                submitted=declared, delta=delta, discrepancy=discrepancy,
                reference=_REFERENCES[check])  # fmt: skip


def run_appraisal(packet: dict) -> dict[str, Any]:
    """Recompute every check in ``packet`` and compare it with submitted ratios."""
    code = str(packet.get("code", "")).strip().upper()
    if code not in SUPPORTED_CODES:
        raise ValueError(
            f"unsupported code {packet.get('code')!r}; supported: {SUPPORTED_CODES}"
        )
    pipe = packet.get("pipe")
    if not isinstance(pipe, dict):
        raise ValueError("packet is missing the 'pipe' block")
    d = _field(pipe, "diameter", "pipe", positive=True)
    t = _field(pipe, "t", "pipe", positive=True)
    f_y = _field(pipe, "SMYS", "pipe", positive=True)
    f_u = _field(pipe, "Fu", "pipe", positive=True)
    e = _field(pipe, "E", "pipe", positive=True)
    ovality = _number(pipe.get("ovality", 0.005), "pipe.ovality")
    nu = _number(pipe.get("poisson_ratio", 0.3), "pipe.poisson_ratio")
    alpha_fab = _number(pipe.get("alpha_fab", 1.0), "pipe.alpha_fab", positive=True)
    tolerance = _number(packet.get("tolerance", 0.01), "tolerance", positive=True)

    cases = packet.get("load_cases")
    if not isinstance(cases, list) or not cases:
        raise ValueError("load_cases must be a non-empty list")

    p_b = pressure_containment_resistance(d, t, f_y, f_u)
    p_c = collapse_pressure(
        d, t, f_y, e, ovality=ovality, poisson_ratio=nu, alpha_fab=alpha_fab
    )
    rows = []
    for index, case in enumerate(cases):
        if not isinstance(case, dict):
            raise ValueError(f"load_cases[{index}] must be a mapping")
        name = str(case.get("name", f"case_{index + 1}"))
        p_i = _field(case, "internal_pressure", name)
        p_e = _field(case, "external_pressure", name)
        p_min = _number(
            case.get("min_internal_pressure", 0.0), f"{name}.min_internal_pressure"
        )
        factor = _number(
            case.get("resistance_factor", 1.0),
            f"{name}.resistance_factor",
            positive=True,
        )
        submitted = case.get("submitted") or {}
        for check, demand, capacity in (
            ("pressure_containment", max(p_i - p_e, 0.0), p_b),
            ("collapse", max(p_e - p_min, 0.0), p_c),
        ):
            rows.append(
                _row(name, check, demand, capacity, factor,
                     submitted.get(check), tolerance)
            )  # fmt: skip

    governing = max(rows, key=lambda r: r["utilization"])
    return {
        "code": code,
        "checks": rows,
        "governing": {k: governing[k] for k in ("case", "check", "utilization")},
        "passes": all(r["passes"] for r in rows),
        "discrepancies": sum(1 for r in rows if r["discrepancy"]),
        "tolerance": tolerance,
    }
