# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Output-driven E305 segment run: ledger, calculation and output checks.

This wraps ``e305_workflow.router`` in the three stages of the output-driven
pipeline pattern (digitalmodel#689, after the diffraction pilot #622):

1. Assumption ledger: every pipe and case value is user supplied except the
   three ``Case`` fields that have defaults. Each default a case leaves out
   is recorded per segment and case.
2. Calculation input: the YAML segment table, run by ``router``.
3. Sanity-checked output: ``sanity_check_e305`` recomputes, for every case,
   the demand at the reported phase from the case inputs, the factored
   demand, the available weight from the weight build-up, the utilisation
   and the demand verdict, and compares each with the reported value.
"""

from __future__ import annotations

import copy
import dataclasses
import math
from collections.abc import Mapping
from pathlib import Path

import yaml

from digitalmodel.common import validate
from digitalmodel.common.assumption_ledger import AssumptionLedger, AssumptionSource, Confidence
from digitalmodel.common.limits import within_limit
from digitalmodel.subsea.on_bottom_stability.e305_simplified import Case, _phase_demand
from digitalmodel.subsea.on_bottom_stability.e305_workflow import BASENAME, router

# Relative tolerance for a reported value against its recomputation; both use
# the same double-precision operations, so only rounding differs.
REL_TOL = 1e-9
_BASIS = {
    "duplicate_current": "Current is counted once in the flow velocity.",
    "phase_rad": "No fixed phase: demand is maximised over the wave phase.",
    "phase_count": "Phase samples seeding the bounded search (numerical, not a standard value).",
}
DEFAULTS = {f.name: f.default for f in dataclasses.fields(Case) if f.name in _BASIS}


def e305_assumptions(params: Mapping) -> AssumptionLedger:
    """Record each ``Case`` default that a case of ``params`` leaves out.

    ``params`` is the ``on_bottom_stability_e305`` mapping; fields are named
    ``<segment id>/<case role>/<field>``. A fully specified table gives an
    empty ledger.
    """
    ledger = AssumptionLedger()
    for segment in _field(params, "segments", BASENAME):
        for case in _field(segment, "cases", "segment"):
            if not isinstance(case, Mapping):
                raise TypeError(f"case must be a mapping, got {type(case).__name__}")
            for name, value in DEFAULTS.items():
                if name not in case:
                    ledger.record(
                        f"{segment.get('id')}/{case.get('role')}/{name}", value,
                        AssumptionSource.ASSUMED_DEFAULT, _BASIS[name], Confidence.HIGH,
                    )
    return ledger


def _field(mapping: object, key: str, where: str) -> object:
    if not isinstance(mapping, Mapping):
        raise TypeError(f"{where} must be a mapping, got {type(mapping).__name__}")
    if key not in mapping:
        raise ValueError(f"{where} is missing {key}")
    return mapping[key]


def _check(name: str, reported: object, expected: object) -> dict:
    if expected is None or reported is None or isinstance(expected, bool):
        passed = reported is expected
    else:
        passed = math.isclose(reported, expected, rel_tol=REL_TOL)
    return {"check": name, "reported": reported, "expected": expected, "passed": passed}


def sanity_check_e305(result: Mapping) -> list[dict]:
    """Recompute every case of a ``router`` result and compare each output.

    Accepted domain: ``segments`` is a nonempty list of mappings, each with a
    nonblank text ``id``, a ``weight`` with finite ``g_m_s2`` (positive),
    ``mass_kg_m``, ``buoyancy_n_m``, ``submerged_weight_n_m`` and
    ``hydrodynamic_diameter_m`` (positive), a ``pipe`` with a positive
    ``water_density_kg_m3`` and ``cases`` whose ``inputs`` build a ``Case``.
    Reported weights and ``phase_rad`` are finite real scalars (Python or
    NumPy); ``utilization`` is finite or None; ``demand_pass`` is a bool.
    Booleans, NaN, None, masked, complex, date or time values and text are
    refused where a number is expected.

    Returns:
        One mapping per check with ``check`` (prefixed ``<id>/<role>:``),
        ``reported``, ``expected`` and ``passed`` (relative ``REL_TOL``).

    Raises:
        TypeError: A value has the wrong type or a container is not a mapping.
        ValueError: A field is missing, blank, not finite or out of its domain.
    """
    segments = _field(result, "segments", "result")
    if not isinstance(segments, list) or not segments:
        raise ValueError("segments must be a nonempty list")
    checks = []
    for segment in segments:
        sid = _field(segment, "id", "segment")
        if not isinstance(sid, str) or not sid.strip():
            raise ValueError("segment id must be nonblank text")
        weight = _field(segment, "weight", sid)
        w = {k: validate.finite(k, _field(weight, k, f"{sid} weight"))
             for k in ("mass_kg_m", "buoyancy_n_m", "submerged_weight_n_m")}
        g = validate.positive("g_m_s2", _field(weight, "g_m_s2", f"{sid} weight"))
        diameter = validate.positive(
            "hydrodynamic_diameter_m", _field(weight, "hydrodynamic_diameter_m", f"{sid} weight"))
        rho = validate.positive("water_density_kg_m3", _field(
            _field(segment, "pipe", sid), "water_density_kg_m3", f"{sid} pipe"))
        submerged = w["mass_kg_m"] * g - w["buoyancy_n_m"]
        checks.append(_check(f"{sid}: submerged weight = mass x g - buoyancy",
                             w["submerged_weight_n_m"], submerged))
        for case in _field(segment, "cases", sid):
            inputs = Case(**_field(case, "inputs", "case"))
            where = f"{sid}/{inputs.role}"
            phase = validate.finite("phase_rad", _field(case, "phase_rad", where))
            got = {k: validate.finite(k, _field(case, k, where)) for k in (
                "unfactored_weight_n_m", "required_weight_n_m", "available_weight_n_m")}
            utilization = _field(case, "utilization", where)
            if utilization is not None:
                utilization = validate.finite("utilization", utilization)
            verdict = _field(case, "demand_pass", where)
            if type(verdict) is not bool:
                raise TypeError(f"demand_pass must be a bool, got {type(verdict).__name__}")
            demand = _phase_demand(inputs, phase, diameter, rho)[0]
            required = got["unfactored_weight_n_m"] * inputs.target_safety_factor
            available = got["available_weight_n_m"]
            checks += [
                _check(f"{where}: demand at reported phase", got["unfactored_weight_n_m"], demand),
                _check(f"{where}: required = demand x target safety factor",
                       got["required_weight_n_m"], required),
                _check(f"{where}: available = segment submerged weight", available, submerged),
                _check(f"{where}: utilization = required / available", utilization,
                       got["required_weight_n_m"] / available if available > 0 else None),
                _check(f"{where}: demand_pass = required within available", verdict,
                       available > 0 and within_limit(got["required_weight_n_m"], available)),
            ]
    return checks


def checked_e305_from_yaml(path: str | Path) -> dict:
    """Run a YAML segment table with its assumption ledger and output checks.

    The ``outputs`` block is ignored, so nothing is written before the
    checks pass; the caller saves the returned mapping.

    Returns:
        The ``router`` result plus ``assumption_ledger`` (ledger ``to_dict``)
        and ``sanity_checks`` (all passed).

    Raises:
        OSError, yaml.YAMLError: The file cannot be read or parsed.
        TypeError, ValueError: As ``router`` and ``sanity_check_e305``, or a
            check fails.
    """
    cfg = yaml.safe_load(Path(path).read_text(encoding="utf-8"))
    params = copy.deepcopy(_field(cfg, BASENAME, str(path)))
    params.pop("outputs", None)
    ledger = e305_assumptions(params)
    result = router({BASENAME: params})[BASENAME + "_result"]
    checks = sanity_check_e305(result)
    failed = [check["check"] for check in checks if not check["passed"]]
    if failed:
        raise ValueError(f"E305 output sanity check failed: {'; '.join(failed)}")
    return {**result, "assumption_ledger": ledger.to_dict(), "sanity_checks": checks}
