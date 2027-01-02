# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Output-driven F109 absolute-stability run: ledger, calculation and checks.

The three stages of the output-driven pipeline pattern (digitalmodel#689,
after the diffraction pilot #622), for the absolute static check of
``dnv_rp_f109`` (clause locators assumed there):

1. Assumption ledger: every pipe, load and check value is user supplied
   except gravity, fixed at 9.81 m/s2 by ``submerged_weight_per_meter``,
   and the passive resistance ``F_R_N_m`` (0 N/m) when the spec leaves it out.
2. Calculation input: a YAML ``on_bottom_stability_f109_absolute`` block of
   ``pipe``, ``loads`` and ``check``, run by ``submerged_weight_per_meter``,
   ``absolute_peak_loads`` (on the coated diameter) and
   ``absolute_stability_check``.
3. Sanity-checked output: ``sanity_check_f109`` recomputes the weight, the
   peak loads, KC, M, both utilisations, the governing check and the verdict
   from the inputs with its own arithmetic and compares each reported value.
"""

from __future__ import annotations

import copy
import math
from collections.abc import Mapping
from pathlib import Path

import yaml

from digitalmodel.common import validate
from digitalmodel.common.assumption_ledger import AssumptionLedger, AssumptionSource, Confidence
from digitalmodel.common.limits import within_limit
from digitalmodel.subsea.on_bottom_stability.dnv_rp_f109 import (
    absolute_peak_loads, absolute_stability_check, submerged_weight_per_meter,
)

BASENAME = "on_bottom_stability_f109_absolute"
G_M_S2 = 9.81  # fixed inside submerged_weight_per_meter
REL_TOL = 1e-9
_FIELDS = {
    "pipe": ("D_outer_m", "t_wall_m", "rho_steel_kg_m3", "rho_coat_kg_m3", "t_coat_m",
             "rho_contents_kg_m3", "rho_w_kg_m3"),
    "loads": ("U_extreme_m_s", "T_extreme_s", "V_extreme_m_s", "C_H", "C_Z",
              "reduction_horizontal", "reduction_vertical"),
    "check": ("mu_soil", "gamma_SC"),
}
_OPTIONAL = {"F_R_N_m": 0.0, "passive_resistance_basis": None}


def _group(spec: object, name: str) -> dict:
    if not isinstance(spec, Mapping):
        raise TypeError(f"spec must be a mapping, got {type(spec).__name__}")
    if name not in spec:
        raise ValueError(f"spec is missing {name}")
    raw = spec[name]
    if not isinstance(raw, Mapping):
        raise TypeError(f"{name} must be a mapping, got {type(raw).__name__}")
    allowed = set(_FIELDS[name]) | (set(_OPTIONAL) if name == "check" else set())
    missing, extra = sorted(set(_FIELDS[name]) - set(raw)), sorted(set(raw) - allowed)
    if missing or extra:
        raise ValueError(f"{name}: missing {missing}, unknown {extra}")
    values = {k: validate.finite(f"{name}/{k}", raw[k]) for k in _FIELDS[name]}
    if name == "check":
        values["F_R_N_m"] = validate.finite("check/F_R_N_m", raw.get("F_R_N_m", 0.0))
        basis = raw.get("passive_resistance_basis")
        if basis is not None and not isinstance(basis, str):
            raise TypeError(f"passive_resistance_basis must be text, got {type(basis).__name__}")
        values["passive_resistance_basis"] = basis
    return values


def f109_assumptions(spec: Mapping) -> AssumptionLedger:
    """Record gravity and, when ``check`` leaves it out, ``F_R_N_m``."""
    ledger = AssumptionLedger()
    ledger.record("g_m_s2", G_M_S2, AssumptionSource.ASSUMED_DEFAULT,
                  "Gravity fixed by submerged_weight_per_meter.", Confidence.HIGH)
    _group(spec, "check")
    if "F_R_N_m" not in spec["check"]:
        ledger.record("check/F_R_N_m", 0.0, AssumptionSource.ASSUMED_DEFAULT,
                      "No passive resistance is counted.", Confidence.HIGH)
    return ledger


def run_f109(spec: Mapping) -> dict:
    """Run the weight, peak-load and absolute checks of one spec.

    Accepted domain: as ``_group`` (every listed field present, finite real
    scalar, no unknown field) and then as the three ``dnv_rp_f109`` functions.
    """
    inputs = {name: _group(spec, name) for name in _FIELDS}
    p, lo, c = inputs["pipe"], inputs["loads"], inputs["check"]
    weight = submerged_weight_per_meter(**p)
    diameter = p["D_outer_m"] + 2 * p["t_coat_m"]
    peaks = absolute_peak_loads(p["rho_w_kg_m3"], diameter, **lo)
    result = absolute_stability_check(weight, peaks.horizontal_N_m, peaks.lift_N_m,
                                      c["mu_soil"], c["gamma_SC"], F_R_N_m=c["F_R_N_m"],
                                      passive_resistance_basis=c["passive_resistance_basis"])
    d = result.details
    return {
        "inputs": inputs, "W_s_N_m": weight, "hydrodynamic_diameter_m": diameter,
        "dynamic_pressure_N_m": peaks.dynamic_pressure_N_m, "F_H_N_m": peaks.horizontal_N_m,
        "F_L_N_m": peaks.lift_N_m, "KC_extreme": peaks.KC_extreme,
        "current_ratio": peaks.current_ratio,
        "lateral_utilisation": d["lateral_utilisation"],
        "vertical_utilisation": d["vertical_utilisation"],
        "utilisation": result.utilisation, "is_stable": result.is_stable,
        "governing_check": d["governing_check"],
    }


def _check(name: str, reported: object, expected: object) -> dict:
    if isinstance(expected, (bool, str)):
        passed = reported == expected and type(reported) is type(expected)
    else:
        passed = math.isclose(validate.real(name, reported), expected, rel_tol=REL_TOL)
    return {"check": name, "reported": reported, "expected": expected, "passed": passed}


def sanity_check_f109(result: Mapping) -> list[dict]:
    """Recompute each output of ``run_f109`` from ``result["inputs"]``.

    Accepted domain: ``inputs`` holds ``pipe``, ``loads`` and ``check`` as
    ``_group`` accepts them (finite real scalars, Python or NumPy; booleans,
    NaN, None, masked, complex, timedelta, datetime and text refused).
    Returns one mapping per check with ``check``, ``reported``, ``expected``
    and ``passed`` (relative ``REL_TOL``; exact for the verdict and governor).
    """
    inputs = result["inputs"] if isinstance(result, Mapping) and "inputs" in result else None
    p, lo, c = (_group(inputs, name) for name in ("pipe", "loads", "check"))
    D, t, tc = p["D_outer_m"], p["t_wall_m"], p["t_coat_m"]
    coated, inner = D + 2 * tc, D - 2 * t
    weight = G_M_S2 * math.pi / 4 * (
        p["rho_steel_kg_m3"] * (D**2 - inner**2) + p["rho_coat_kg_m3"] * (coated**2 - D**2)
        + p["rho_contents_kg_m3"] * inner**2 - p["rho_w_kg_m3"] * coated**2)
    q = 0.5 * p["rho_w_kg_m3"] * coated * (lo["U_extreme_m_s"] + lo["V_extreme_m_s"]) ** 2
    fh, fl = lo["reduction_horizontal"] * lo["C_H"] * q, lo["reduction_vertical"] * lo["C_Z"] * q
    mu, gamma = c["mu_soil"], c["gamma_SC"]
    capacity = mu * weight + c["F_R_N_m"]
    lateral = gamma * (fh + mu * fl) / capacity if weight > 0 and capacity > 0 else math.inf
    vertical = gamma * fl / weight if weight > 0 else math.inf
    governing = ("unsupported" if weight <= 0 else "no_load" if fh == fl == 0 else
                 "uplift" if vertical >= lateral else "absolute_lateral")
    utilisation = max(lateral, vertical)
    return [
        _check("W_s = submerged weight of pipe", result["W_s_N_m"], weight),
        _check("hydrodynamic diameter = D + 2 t_coat", result["hydrodynamic_diameter_m"], coated),
        _check("q = 0.5 rho D (U + V)^2", result["dynamic_pressure_N_m"], q),
        _check("F_H = r_H C_H q", result["F_H_N_m"], fh),
        _check("F_L = r_Z C_Z q", result["F_L_N_m"], fl),
        _check("KC = U T / D", result["KC_extreme"], lo["U_extreme_m_s"] * lo["T_extreme_s"] / coated),
        _check("M = V / U", result["current_ratio"], lo["V_extreme_m_s"] / lo["U_extreme_m_s"]),
        _check("lateral = gamma (F_H + mu F_L) / (mu W + F_R)", result["lateral_utilisation"], lateral),
        _check("vertical = gamma F_L / W", result["vertical_utilisation"], vertical),
        _check("utilisation = max(lateral, vertical)", result["utilisation"], utilisation),
        _check("is_stable = utilisation within 1", result["is_stable"], within_limit(utilisation, 1.0)),
        _check("governing check", result["governing_check"], governing),
    ]


def checked_f109_from_yaml(path: str | Path) -> dict:
    """Run a YAML spec with its assumption ledger and output checks.

    Returns the ``run_f109`` result plus ``assumption_ledger`` and
    ``sanity_checks`` (all passed). Raises OSError or yaml.YAMLError for an
    unreadable file, TypeError or ValueError for a missing block, an input
    outside the domain or a failed check.
    """
    cfg = yaml.safe_load(Path(path).read_text(encoding="utf-8"))
    if not isinstance(cfg, Mapping) or BASENAME not in cfg:
        raise ValueError(f"{path} is missing {BASENAME}")
    spec = copy.deepcopy(cfg[BASENAME])
    ledger = f109_assumptions(spec)
    result = run_f109(spec)
    checks = sanity_check_f109(result)
    failed = [check["check"] for check in checks if not check["passed"]]
    if failed:
        raise ValueError(f"F109 output sanity check failed: {'; '.join(failed)}")
    return {**result, "assumption_ledger": ledger.to_dict(), "sanity_checks": checks}
