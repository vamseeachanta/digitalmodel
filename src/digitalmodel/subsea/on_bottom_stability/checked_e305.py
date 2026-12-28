# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Output-driven E305 segment run: ledger, calculation and output checks.

This wraps ``e305_workflow.router`` in the three stages of the output-driven
pipeline pattern (digitalmodel#689, after the diffraction pilot #622):

1. Assumption ledger: every pipe and case value is user supplied except the
   three ``Case`` fields that have defaults. Each default a case leaves out
   is recorded per segment and case.
2. Calculation input: the YAML segment table, run by ``router``.
3. Sanity-checked output: ``sanity_check_e305`` rebuilds each segment's
   weight from its pipe, checks that each segment holds one case per role
   and that the reported phase is the fixed input phase or the maximum over
   phase, then recomputes, for every case, the demand and its terms at that
   phase, the factored demand, the available weight, the utilisation, the
   safety factor, the demand verdict and K and M, and compares each with
   the reported value (#7326 after-merge read).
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
from digitalmodel.subsea.on_bottom_stability.e305_simplified import (
    Case, Pipe, _max_phase_demand, _phase_demand, dimensionless_ratios, weight_build_up,
)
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


_ROLES = {"extreme_wave", "extreme_current"}
# Case inputs that are real numbers; the text, bool and integer fields are
# checked by ``Case`` itself.
_CASE_REALS = ("wave_velocity_m_s", "current_m_s", "period_s", "R", "Fw", "cd", "cm", "cl",
               "mu", "target_safety_factor", "gamma_st")
_PIPE_FIELDS = tuple(f.name for f in dataclasses.fields(Pipe))
_WEIGHT_FIELDS = ("mass_kg_m", "weight_n_m", "buoyancy_n_m", "submerged_weight_n_m",
                  "hydrodynamic_diameter_m", "g_m_s2")


def _field(mapping: object, key: str, where: str) -> object:
    if not isinstance(mapping, Mapping):
        raise TypeError(f"{where} must be a mapping, got {type(mapping).__name__}")
    if key not in mapping:
        raise ValueError(f"{where} is missing {key}")
    return mapping[key]


def _optional_finite(name: str, value: object) -> float | None:
    return None if value is None else validate.finite(name, value)


def _check(name: str, reported: object, expected: object, *, rel_tol: float = REL_TOL) -> dict:
    if expected is None or reported is None or isinstance(expected, (bool, str)):
        passed = reported is expected if not isinstance(expected, str) else reported == expected
    else:
        passed = math.isclose(reported, expected, rel_tol=rel_tol)
    return {"check": name, "reported": reported, "expected": expected, "passed": passed}


def _physical_input(name: str, value: object) -> float:
    """Check bounds on the original scalar even when its float rounds to 0 or 1."""
    number = validate.finite(name, value)
    if value < 0:
        raise ValueError(f"{name} must be nonnegative")
    if name == "field_joint_fraction" and value > 1:
        raise ValueError("field_joint_fraction must be at most one")
    return number


def _rebuilt_pipe(segment: Mapping, sid: str) -> Pipe:
    raw = _field(segment, "pipe", sid)
    values = {name: _physical_input(name, _field(raw, name, f"{sid} pipe")) for name in _PIPE_FIELDS}
    extra = sorted(set(raw) - set(_PIPE_FIELDS))
    if extra:
        raise ValueError(f"{sid} pipe has unknown fields {extra}")
    return Pipe(**values)


def _rebuilt_case(case: object, sid: str) -> Case:
    raw = _field(case, "inputs", f"{sid} case")
    if not isinstance(raw, Mapping):
        raise TypeError(f"{sid} case inputs must be a mapping, got {type(raw).__name__}")
    values = dict(raw)
    for name in _CASE_REALS:
        values[name] = _physical_input(name, _field(raw, name, f"{sid} case inputs"))
    if "phase_rad" in values:
        values["phase_rad"] = _optional_finite("phase_rad", values["phase_rad"])
    return Case(**values)


def _qualification_checks(record, where):
    return [_check(f"{where}: {key}", _field(record, key, where), expected)
            for key, expected in (("qualified", False), ("os_f101_status", "not_established"))]


def sanity_check_e305(result: Mapping) -> list[dict]:
    """Recompute every case of a ``router`` result and compare each output.

    Accepted domain: ``result`` has a positive finite ``g`` and ``segments``,
    a nonempty list of mappings with unique nonblank text ``id`` values. Each
    segment has a ``pipe`` that builds a ``Pipe`` (every field present, finite
    and real, no unknown field), a ``weight`` with the six reported weight
    fields and ``cases``, a list of exactly two case mappings whose ``role``
    values are ``extreme_wave`` and ``extreme_current``, each equal to its
    ``inputs.role``. Each case's ``inputs`` build a ``Case``. Reported numbers
    are finite real scalars (Python, NumPy, Decimal or Fraction);
    ``utilization``, ``safety_factor`` and ``M`` may be None;
    ``demand_pass`` and ``duplicate_current`` are bool. Booleans, NumPy
    booleans, NaN, None, masked, complex, timedelta, date or time values and
    text are refused where a number is expected.

    The weight block is rebuilt from ``pipe`` and ``g``. The governing phase
    is checked: a fixed ``inputs.phase_rad`` must be the reported phase, and
    with no fixed phase the reported demand must be the maximum over phase.
    The demand and its drag, inertia and lift terms are recomputed at the
    reported phase. The fixed input phase or searched maximum and rebuilt
    weight govern the factored demand, utilisation, safety factor and verdict.

    Returns:
        One mapping per check with ``check`` (prefixed ``<id>`` or
        ``<id>/<role>:``), ``reported``, ``expected`` and ``passed``
        (relative ``REL_TOL``, exact for a copied fixed phase).

    Raises:
        TypeError: A value has the wrong type or a container is not a mapping.
        ValueError: A field is missing, blank, not finite or out of its
            domain, a segment id repeats, or a segment does not hold exactly
            one case per role.
    """
    segments = _field(result, "segments", "result")
    if not isinstance(segments, list) or not segments:
        raise ValueError("segments must be a nonempty list")
    g = validate.positive("g", _field(result, "g", "result"))
    checks = _qualification_checks(result, "result")
    seen = set()
    for segment in segments:
        sid = _field(segment, "id", "segment")
        if not isinstance(sid, str):
            raise TypeError(f"segment id must be text, got {type(sid).__name__}")
        if not sid.strip():
            raise ValueError("segment id must be nonblank text")
        if sid in seen:
            raise ValueError(f"segment id {sid!r} is repeated")
        seen.add(sid)
        weight = _field(segment, "weight", sid)
        w = {k: validate.finite(k, _field(weight, k, f"{sid} weight")) for k in _WEIGHT_FIELDS}
        pipe = _rebuilt_pipe(segment, sid)
        built = weight_build_up(pipe, g=g)
        diameter, rho = built.hydrodynamic_diameter_m, pipe.water_density_kg_m3
        checks.append(_check(f"{sid}: submerged weight = mass x g - buoyancy",
                             w["submerged_weight_n_m"], w["mass_kg_m"] * w["g_m_s2"] - w["buoyancy_n_m"]))
        checks += [_check(f"{sid}: {k} = weight build-up of pipe", w[k], getattr(built, k))
                   for k in _WEIGHT_FIELDS]
        cases = _field(segment, "cases", sid)
        if not isinstance(cases, list) or len(cases) != 2:
            raise ValueError(f"{sid} cases must be a list of exactly two cases")
        if any(not isinstance(case, Mapping) for case in cases):
            raise TypeError(f"{sid} cases must be mappings")
        if {case.get("role") for case in cases} != _ROLES:
            raise ValueError(f"{sid} cases must hold one extreme_wave and one extreme_current case")
        for case in cases:
            inputs = _rebuilt_case(case, sid)
            if case["role"] != inputs.role:
                raise ValueError(f"{sid} case role {case['role']!r} differs from its inputs")
            where = f"{sid}/{inputs.role}"
            checks += _qualification_checks(case, where)
            phase = validate.finite("phase_rad", _field(case, "phase_rad", where))
            got = {k: validate.finite(k, _field(case, k, where)) for k in (
                "unfactored_weight_n_m", "required_weight_n_m", "available_weight_n_m",
                "drag_n_m", "inertia_n_m", "lift_n_m", "K", "R", "Fw", "period_s",
                "gamma_st_requested")}
            optional = {k: _optional_finite(k, _field(case, k, where))
                        for k in ("utilization", "safety_factor", "M")}
            flags = {k: _field(case, k, where) for k in ("demand_pass", "duplicate_current")}
            for k, flag in flags.items():
                if type(flag) is not bool:
                    raise TypeError(f"{k} must be a bool, got {type(flag).__name__}")
            application = _field(case, "reduction_application", where)
            demand, _, drag, inertia, lift = _phase_demand(inputs, phase, diameter, rho)
            if inputs.phase_rad is not None:
                checks.append(_check(f"{where}: phase = fixed input phase", phase,
                                     inputs.phase_rad, rel_tol=0.0))
                governing = _phase_demand(inputs, inputs.phase_rad, diameter, rho)[0]
            else:
                governing = _max_phase_demand(inputs, diameter, rho)[0]
                checks.append(_check(f"{where}: demand = maximum over phase", demand, governing))
            required = governing * inputs.target_safety_factor
            available = built.submerged_weight_n_m
            K, M = dimensionless_ratios(inputs.wave_velocity_m_s, inputs.period_s,
                                        inputs.current_m_s, diameter)
            checks += [
                _check(f"{where}: demand at reported phase", got["unfactored_weight_n_m"], demand),
                _check(f"{where}: drag at reported phase", got["drag_n_m"], drag),
                _check(f"{where}: inertia at reported phase", got["inertia_n_m"], inertia),
                _check(f"{where}: lift at reported phase", got["lift_n_m"], lift),
                _check(f"{where}: required = demand x target safety factor",
                       got["required_weight_n_m"], required),
                _check(f"{where}: available = segment submerged weight",
                       got["available_weight_n_m"], available),
                _check(f"{where}: utilization = required / available", optional["utilization"],
                       required / available if available > 0 else None),
                _check(f"{where}: safety factor = available / demand", optional["safety_factor"],
                       available / governing if governing > 0 else None),
                _check(f"{where}: demand_pass = required within available", flags["demand_pass"],
                       available > 0 and within_limit(required, available)),
                _check(f"{where}: K = wave velocity x period / diameter", got["K"], K),
                _check(f"{where}: M = current / wave velocity", optional["M"], M),
                _check(f"{where}: R = input R", got["R"], inputs.R),
                _check(f"{where}: Fw = input Fw", got["Fw"], inputs.Fw),
                _check(f"{where}: period = input period", got["period_s"], inputs.period_s),
                _check(f"{where}: gamma_st recorded = input gamma_st",
                       got["gamma_st_requested"], inputs.gamma_st),
                _check(f"{where}: duplicate_current = input", flags["duplicate_current"],
                       inputs.duplicate_current),
                _check(f"{where}: reduction_application = input", application,
                       inputs.reduction_application),
            ]
    return checks


class _UniqueLoader(yaml.SafeLoader):
    """Safe loader that refuses a key written twice in one mapping."""

    def __init__(self, stream):
        super().__init__(stream)
        self._checked = set()

    def flatten_mapping(self, node):
        """Accept a YAML mapping with unique explicit keys and at most one merge.

        A merge may contain one mapping or an ordered sequence of mappings.
        A quoted '<<' is an ordinary string key.
        """
        # Check each mapping's own keys once, before merging. PyYAML flattens
        # a merged mapping in place and revisits it at every later alias, when
        # its inherited and overriding keys both appear in node.value.
        if node not in self._checked:
            self._checked.add(node)
            seen = set()
            seen_merge = False
            for key, _ in node.value:
                if key.tag == "tag:yaml.org,2002:merge":
                    if seen_merge:
                        raise ValueError(f"duplicate YAML key '<<' at {key.start_mark}")
                    seen_merge = True
                    continue
                name = self.construct_object(key)
                if name in seen:
                    raise ValueError(f"duplicate YAML key {name!r} at {key.start_mark}")
                seen.add(name)
        super().flatten_mapping(node)


def checked_e305_from_yaml(path: str | Path) -> dict:
    """Run a YAML segment table with its assumption ledger and output checks.

    The ``outputs`` block is ignored, so nothing is written before the
    checks pass; the caller saves the returned mapping.

    Returns:
        The ``router`` result plus ``assumption_ledger`` (ledger ``to_dict``)
        and ``sanity_checks`` (all passed).

    Raises:
        OSError, yaml.YAMLError: The file cannot be read or parsed.
        TypeError: The file or its ``on_bottom_stability_e305`` block is not
            a mapping, or as ``router`` and ``sanity_check_e305``.
        ValueError: The block is missing, as ``router`` and
            ``sanity_check_e305``, or a check fails.
    """
    cfg = yaml.load(Path(path).read_text(encoding="utf-8"), Loader=_UniqueLoader)
    block = _field(cfg, BASENAME, str(path))
    if not isinstance(block, Mapping):
        raise TypeError(f"{BASENAME} must be a mapping, got {type(block).__name__}")
    params = copy.deepcopy(block)
    params.pop("outputs", None)
    ledger = e305_assumptions(params)
    result = router({BASENAME: params})[BASENAME + "_result"]
    checks = sanity_check_e305(result)
    failed = [check["check"] for check in checks if not check["passed"]]
    if failed:
        raise ValueError(f"E305 output sanity check failed: {'; '.join(failed)}")
    return {**result, "assumption_ledger": ledger.to_dict(), "sanity_checks": checks}
