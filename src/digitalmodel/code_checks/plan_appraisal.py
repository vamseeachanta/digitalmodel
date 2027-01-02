"""Packet-driven independent plan-appraisal runner (issue #5825, slice 1).

Recomputes unity checks from a structured appraisal packet, compares them with
the utilisation ratios a submitter declared, and reports the governing failure
mode. Slice 1 covers rigid-pipeline pressure containment and external-pressure
collapse through :mod:`digitalmodel.code_checks.dnv_os_f101`. A packet with
code ``API-RP-2A-WSD`` goes to :mod:`.plan_appraisal_members` (tubular member
checks), ``AISC-360`` to :mod:`.plan_appraisal_aisc_h1` (H1 interaction from
submitted strengths), ``AISC-360-22`` to :mod:`.plan_appraisal_aisc` (W-shape members,
Chapters E, F and H) and ``DNVGL-ST-N001`` to :mod:`.plan_appraisal_lifting`
(padeye lift points). Other codes are rejected (fail closed) until their slices land.

Packet (consistent units, e.g. mm / MPa); unknown keys are rejected::

    {"code": "DNV-ST-F101",
     "pipe": {"diameter", "t", "SMYS", "Fu", "E",
              optional "t2" (propagation), "ovality", "poisson_ratio" (-1 < nu <= 0.5),
              "alpha_fab" (0 < alpha_fab <= 1)},
     "load_cases": [{"name", "internal_pressure" (p_li, the local incidental
                     pressure of Eq. 5.6, not the design pressure),
                     "external_pressure",
                     optional "min_internal_pressure" (p_min for collapse,
                     default 0, must not exceed internal_pressure),
                     optional "resistance_factors": {check_name: gamma_m *
                     gamma_SC for that check, >= 1},
                     optional "submitted": {check_name: ratio >= 0}}],
     optional "tolerance": relative discrepancy limit, default 0.01,
     optional "additional_checks": list of extra check names, from
     ``ADDITIONAL_CHECKS`` (``"propagation_buckling"``, ``"local_buckling"``)}

``local_buckling`` (opt in, #5945) needs per case ``design_moment`` (Md) and
``design_effective_tension`` (Sd), real and finite of either sign, in the
units of fy x length^3 and fy x length^2 (N.mm and N for mm / MPa). It runs
:func:`dnv_os_f101.local_buckling_lcc` (Sec.5 D600) with Mp = fy (D-t)^2 t,
Sp = fy pi (D-t) t and gamma_m * gamma_SC of "other checks". With
p_i > p_e it uses Eq. 5.20 ((p_i - p_e) / Pb, unfactored); otherwise Eq. 5.28
(gamma (p_e - p_min) / Pc). alpha_c and alpha_p (Eq. 5.22 to 5.24) and the
validity limits of the equations are not applied, so the row is always a
screen (``code_pass`` None). A UF within 1e-9 of 1 passes.

``propagation_buckling`` (opt in, #5945) checks pe - p_min against
Ppr / (gamma_m * gamma_SC), with Ppr = 35 fy alpha_fab (t2/D)^2.5 from
:func:`dnv_os_f101.propagation_pressure` (DNV-OS-F101 2013 Sec.5 D500,
Eq. 5.15 and 5.16, clauses not verified). Its tabulated factors are those of
collapse (gamma_SC for "other checks"). Once opted in, every case needs its
factor for a factored check. Outside 15 < D/t2 < 45 (a ratio within 1e-9 of
an edge counts as on it, so out) Ppr is extrapolated and the row is a
screen. Its unity check counts a ratio within 1e-9 of 1 as passing, as
:func:`dnv_os_f101.propagation_check` does.

Supply ``pipe.t`` as t1 for containment and collapse and ``pipe.t2`` as t2
for propagation. For operation, subtract both the applicable corrosion and
erosion allowances from the nominal wall to obtain t2. Subtract fabrication
tolerance from t2 to obtain t1 (Karamanos, 2023, §8.3.1, Table 8.1).
The caller supplies these finite real thicknesses in the same units as the
diameter, with 0 < t1 <= t2 < D/2. Specify both even when equal. If t2 is
absent, the propagation screen uses t1 and the packet cannot establish a
code verdict.

Input check names are ``pressure_containment`` and ``collapse``. A matched
low-class pair also produces a ``system_pressure_test`` row for the assumed
1.03 multiplier on net incidental pressure. It participates in the governing
decision and leaves the submitted containment comparison separate.
The two input checks take distinct resistance factors
(e.g. gamma_m * gamma_SC, medium class: containment 1.15 x 1.138, collapse
1.15 x 1.14). A case is a factored code check only when both of its factors
are the tabulated gamma_m * gamma_SC of one safety class (``CODE_FACTORS``,
DNV-OS-F101 Oct 2013 Table 5-2 p.68 and Table 5-3 p.69); the tabulated value
is then used. Matching requires an exact literal, binary64 product or
supported binary32 form. Any other factor (1.0, a rounded value, one copied from the
other check, or two classes in one case) is applied as given and the case is
an unfactored screen, never a code pass. One safety class per case is an
assumption of this tool, not a rule of the code: Table 5-3 footnote 4 lets
parts of a pipeline in location class 1 take resistance safety class medium
for pressure containment while the other checks stay high (containment
1.15 x 1.138 = 1.3087 with collapse 1.15 x 1.26 = 1.449). The tool does not
assess that pair; it reports it as a screen (``code_pass`` None). A check without a factor is computed
with 1.0 and is also a screen. The reported ovality is the value the collapse
solver used, max(input, 0.005) (Eq. 5.14); the input is reported beside it.
NumPy time values (timedelta64, datetime64, NaT) are refused as numbers.
Pressures, supplied factors, submitted ratios and tolerance stay exact
through subtraction, utilisation, unity checks, ranking and comparison.
Only reported values are rounded. Capacities are the characteristic
resistances of ``dnv_os_f101``; the clause references follow that module and
are not verified against the licensed text, which the output states.
"""

from __future__ import annotations

import math
import struct
import warnings
from fractions import Fraction
from numbers import Integral, Rational, Real
from typing import Any

from digitalmodel.code_checks.dnv_os_f101 import (
    MINIMUM_OVALITY,
    PROPAGATION_D_OVER_T_RANGE,
    PropagationValidityWarning,
    collapse_pressure,
    elastic_collapse_pressure,
    local_buckling_lcc,
    plastic_axial_capacity,
    plastic_moment_capacity,
    plastic_collapse_pressure,
    pressure_containment_resistance,
    propagation_pressure,
)
from digitalmodel.common.limits import LIMIT_REL_TOL, within_limit

SUPPORTED_CODES = ("DNV-ST-F101", "DNV-OS-F101")
CHECKS = ("pressure_containment", "collapse")
ADDITIONAL_CHECKS = ("propagation_buckling", "local_buckling")
LCC_LOADS = ("design_moment", "design_effective_tension")
_REFERENCES = {
    "pressure_containment": "DNV-OS-F101 (2013) Sec.5 D, pressure containment "
    "(clause not verified)",
    "system_pressure_test": "DNV-OS-F101 (2013) Eq. 5.6, Table 5-3 note 2 "
    "and Table 5-9 (assumed 1.03 on net pressure, clauses not verified)",
    "collapse": "DNV-OS-F101 (2013) Sec.5 D401, external-pressure collapse "
    "(clause not verified)",
    "propagation_buckling": "DNV-OS-F101 (2013) Sec.5 D500, Eq. 5.15 and 5.16, "
    "propagation buckling (clauses not verified)",
    "local_buckling": "DNV-OS-F101 (2013) Sec.5 D600, Eq. 5.20 (internal) and "
    "Eq. 5.28 (external overpressure), load-controlled combined loading; "
    "alpha_c and alpha_p not applied (clauses not verified)",
}
_PACKET_KEYS = {"code", "pipe", "load_cases", "tolerance", "additional_checks"}
_PIPE_KEYS = {"diameter", "t", "SMYS", "Fu", "E", "ovality", "poisson_ratio",
              "alpha_fab"}  # fmt: skip
_CASE_KEYS = {"name", "internal_pressure", "external_pressure",
              "min_internal_pressure", "resistance_factors", "submitted",
              *LCC_LOADS}  # fmt: skip
FACTORED, SCREEN = "factored code check", "unfactored screen"
# DNV-ST-F101 factors per Karamanos (2023), sec. 8.3.1, Table 8.2.
# DNV-OS-F101 (Oct 2013): gamma_m = 1.15 for SLS/ULS/ALS (Table 5-2, p.68);
# gamma_SC low/medium/high (Table 5-3, p.69): pressure containment
# 1.046/1.138/1.308, other checks 1.04/1.14/1.26.
GAMMA_M = 1.15
GAMMA_SC = {
    "pressure_containment": {"low": 1.046, "medium": 1.138, "high": 1.308},
    "collapse": {"low": 1.04, "medium": 1.14, "high": 1.26},
}
GAMMA_SC["propagation_buckling"] = GAMMA_SC["collapse"]  # "other checks"
GAMMA_SC["local_buckling"] = GAMMA_SC["collapse"]
# gamma_m * gamma_SC, written out: 1.2029/1.3087/1.5042 and 1.196/1.311/1.449.
CODE_FACTORS = {
    "pressure_containment": {"low": 1.2029, "medium": 1.3087, "high": 1.5042},
    "collapse": {"low": 1.196, "medium": 1.311, "high": 1.449},
}
CODE_FACTORS["propagation_buckling"] = CODE_FACTORS["collapse"]
CODE_FACTORS["local_buckling"] = CODE_FACTORS["collapse"]
CODE_MINIMUM_FACTORS = {k: min(v.values()) for k, v in CODE_FACTORS.items()}
# Match pipeline_pressure.dnv_containment_resistance_factor for class low.
# Keep the published multiplier exact through the unity comparison.
_LOW_TEST_FACTOR = Fraction(CODE_FACTORS["pressure_containment"]["low"]) * Fraction(
    "1.03"
)
CODE_MINIMUM_FACTORS["system_pressure_test"] = float(_LOW_TEST_FACTOR)


def _f32(x: float) -> float:
    """Round ``x`` to the nearest IEEE binary32 value."""
    return struct.unpack("f", struct.pack("f", x))[0]


def _representations(literal: float, gamma_sc: float) -> frozenset[float]:
    """Exact numeric forms one tabulated factor can arrive in: the literal, the
    binary64 product, and their binary32 forms. Nothing nearby is accepted."""
    return frozenset({
        literal, _f32(literal), GAMMA_M * gamma_sc, gamma_sc * GAMMA_M,
        _f32(GAMMA_M * gamma_sc), _f32(_f32(GAMMA_M) * _f32(gamma_sc)),
    })  # fmt: skip


FACTOR_REPRESENTATIONS = {
    check: {cls: _representations(value, GAMMA_SC[check][cls])
            for cls, value in values.items()}
    for check, values in CODE_FACTORS.items()
}  # fmt: skip


def _safety_class(check: str, factor: Fraction | None) -> str | None:
    """Return the class whose tabulated factor ``factor`` exactly represents.

    ``factor`` is the exact input; Fraction == float compares exactly, so a
    value that only rounds to a supported form does not match."""
    if factor is None:
        return None
    for cls, forms in FACTOR_REPRESENTATIONS[check].items():
        if factor in forms:
            return cls
    return None


def _utilization(gamma: float | Fraction, demand: Fraction, capacity: float,
                 where: str) -> tuple[float, Fraction]:  # fmt: skip
    """Return (gamma * demand / capacity correctly rounded, exact ratio).

    ``demand`` is the exact pressure difference, so neither the subtraction
    nor the product loses an exceedance; the ratio has no intermediate
    overflow (2 x 1e308) or underflow (1e-322 / Pb). The unity check and the
    governing case use the exact ratio; only the reported ratio is rounded."""
    exact = Fraction(gamma) * demand / Fraction(capacity)
    try:
        return float(exact), exact
    except OverflowError:
        raise ValueError(
            f"{where} utilisation is not representable "
            f"({float(gamma)} x {float(demand)} / {capacity})"
        ) from None


def _number(value: Any, name: str, *, positive: bool = False,
            minimum: float | None = None,
            maximum: float | None = None) -> float:  # fmt: skip
    exact = _exact(value, name, positive=positive, minimum=minimum)
    if maximum is not None and exact > maximum:
        raise ValueError(f"{name} must be at most {maximum}, got {value!r}")
    return float(exact)


def _exact(value: Any, name: str, *, positive: bool = False,
           minimum: float | None = None) -> Fraction:  # fmt: skip
    """Validate ``value`` and return it exactly. Integers (Python or NumPy) and
    fractions are kept exact, so 2**53 + 29 is not rounded to 2**53 + 28;
    a value float cannot hold exactly is rejected, not rounded."""
    # np.timedelta64 subclasses np.signedinteger, so it passes the Real test
    # and float() returns its raw count: refuse time values (kinds m and M).
    if getattr(getattr(value, "dtype", None), "kind", None) in ("m", "M"):
        raise ValueError(f"{name} must be a number, not a time value: {value!r}")
    if isinstance(value, bool) or not isinstance(value, Real):
        raise ValueError(f"{name} must be a real number, got {value!r}")
    try:
        number = float(value)
    except OverflowError:
        raise ValueError(f"{name} must be finite, got {value!r}") from None
    if not math.isfinite(number):
        raise ValueError(f"{name} must be finite, got {value!r}")
    if isinstance(value, Integral):
        exact = Fraction(int(value))
    elif isinstance(value, Rational):
        exact = Fraction(int(value.numerator), int(value.denominator))
    elif number == value:  # float, NumPy float of any width that fits exactly
        exact = Fraction(number)
    else:
        raise ValueError(f"{name} cannot be represented exactly, got {value!r}")
    if positive and exact <= 0:
        raise ValueError(f"{name} must be positive, got {value!r}")
    if minimum is not None and exact < Fraction(minimum):
        raise ValueError(f"{name} must be at least {minimum}, got {value!r}")
    return exact


def _field(block: dict, key: str, where: str, *, exact: bool = False,
           **kwargs: Any) -> Any:  # fmt: skip
    if key not in block:
        raise ValueError(f"{where} is missing required field {key!r}")
    convert = _exact if exact else _number
    return convert(block[key], f"{where}.{key}", **kwargs)


def _known(block: dict, allowed: set, where: str) -> None:
    unknown = sorted(str(k) for k in block if k not in allowed)
    if unknown:
        raise ValueError(
            f"{where} has unknown keys {unknown}; allowed: {sorted(allowed)}"
        )


def _per_check(case: dict, key: str, name: str, checks: tuple[str, ...] = CHECKS,
               **kwargs: Any) -> dict[str, Fraction]:  # fmt: skip
    """Validate an optional {check_name: number} mapping exactly; omitted
    means absent."""
    block = case.get(key)
    if block is None:
        if key in case:
            raise ValueError(f"{name}.{key} must be a mapping, got None")
        return {}
    if not isinstance(block, dict):
        raise ValueError(f"{name}.{key} must be a mapping, got {block!r}")
    unknown = sorted(str(k) for k in block if k not in checks)
    if any(k in ADDITIONAL_CHECKS for k in unknown):
        raise ValueError(f"{name}.{key} names {unknown}; list the check in "
                         "packet.additional_checks to run it")  # fmt: skip
    _known(block, set(checks), f"{name}.{key}")
    return {k: _exact(v, f"{name}.{key}.{k}", **kwargs) for k, v in block.items()}


def _additional(packet: dict) -> tuple[str, ...]:
    """Validate ``packet.additional_checks``: a list of distinct exact names."""
    names = packet.get("additional_checks", [])
    if not isinstance(names, list):
        raise ValueError(f"additional_checks must be a list, got {names!r}")
    for name in names:
        if type(name) is not str or name not in ADDITIONAL_CHECKS:
            raise ValueError(f"additional_checks must name only {ADDITIONAL_CHECKS}, "
                             f"got {name!r}")  # fmt: skip
    if len(set(names)) != len(names):
        raise ValueError(f"additional_checks must not repeat a check, got {names!r}")
    return tuple(names)


def _propagation_range(d: float, t: float) -> tuple[float, bool]:
    """D/t and whether it is strictly inside 15 < D/t < 45 (Eq. 5.16); a ratio
    within 1e-9 of an edge counts as on the edge, so outside."""
    ratio = d / t
    low, high = PROPAGATION_D_OVER_T_RANGE
    on_edge = any(
        math.isclose(ratio, edge, rel_tol=LIMIT_REL_TOL) for edge in (low, high)
    )
    return ratio, (low < ratio < high) and not on_edge


def _row(case, check, demand, capacity, factor, safety_class, declared,
         tol, lcc=None) -> tuple[dict[str, Any], Fraction]:  # fmt: skip
    # A matched factor is replaced by its tabulated value, so a computed
    # product (1.15 * 1.046) gives the same result as the literal (1.2029).
    if check == "system_pressure_test":
        gamma = _LOW_TEST_FACTOR
    elif safety_class is not None:
        gamma = CODE_FACTORS[check][safety_class]
    else:
        gamma = Fraction(1) if factor is None else factor  # exact input
    if lcc is not None:  # (Md, Sd, p_i, p_e, p_min, Mp, Sp, Pb, Pc)
        m, s, p_i, p_e, p_min, m_p, s_p, p_b, p_c = lcc
        internal = p_i > p_e
        p_cap = p_b if internal else p_c
        try:
            uf = local_buckling_lcc(m, s, float(p_i if internal else p_min),
                                    float(p_e), m_p, s_p, p_cap,
                                    gamma_m=float(gamma), gamma_sc=1.0)  # fmt: skip
        except ValueError as exc:
            raise ValueError(f"{case}.{check}: {exc}") from None
        utilization, exact = uf.utilisation, Fraction(uf.utilisation)
        demand = capacity = None
    else:
        utilization, exact = _utilization(gamma, demand, capacity, f"{case}.{check}")
    passes = exact <= 1
    if check in ADDITIONAL_CHECKS:  # as the dnv_os_f101 checks
        passes = within_limit(float(exact), 1.0)
    delta = discrepancy = None
    if declared is not None:
        # Compare against the exact ratio; only the reported delta is rounded.
        difference = declared - exact
        delta = float(difference)
        discrepancy = abs(difference) > tol * max(exact, Fraction(1e-12))
        declared = float(declared)
    row = dict(case=case, check=check,
               demand=None if demand is None else float(demand), capacity=capacity,
               resistance_factor=float(gamma),
               resistance_factor_input=None if factor is None else float(factor),
               safety_class=safety_class,
               code_minimum_factor=CODE_MINIMUM_FACTORS[check],
               basis=FACTORED if safety_class is not None else SCREEN,
               utilization=utilization, passes=passes,
               submitted=declared, delta=delta, discrepancy=discrepancy,
               reference=_REFERENCES[check])  # fmt: skip
    if lcc is not None:
        row.update(design_moment=m, design_effective_tension=s, moment_capacity=m_p,
                   axial_capacity=s_p, pressure_capacity=p_cap, basis=SCREEN,
                   pressure_regime="internal" if internal else "external")  # fmt: skip
    return row, exact


def run_appraisal(packet: dict) -> dict[str, Any]:
    """Recompute every check in ``packet`` and compare it with submitted ratios."""
    if not isinstance(packet, dict):
        raise ValueError("packet must be a mapping")
    code = str(packet.get("code", "")).strip().upper()
    if code == "API-RP-2A-WSD":  # tubular members, plan_appraisal_members (#5945)
        from digitalmodel.code_checks.plan_appraisal_members import run_member_appraisal

        return run_member_appraisal(packet)
    if code == "AISC-360":  # submitted strengths (#5825)
        from digitalmodel.code_checks.plan_appraisal_aisc_h1 import run_aisc_appraisal

        return run_aisc_appraisal(packet)
    if code == "AISC-360-22":  # W-shape members, plan_appraisal_aisc (#5945)
        from digitalmodel.code_checks.plan_appraisal_aisc import run_aisc_appraisal

        return run_aisc_appraisal(packet)
    if code == "DNVGL-ST-N001":  # padeye lift points, plan_appraisal_lifting (#5825)
        from digitalmodel.code_checks.plan_appraisal_lifting import (
            run_lifting_appraisal,
        )

        return run_lifting_appraisal(packet)
    if code not in SUPPORTED_CODES:
        raise ValueError(
            f"unsupported code {packet.get('code')!r}; supported: {SUPPORTED_CODES}"
        )
    _known(packet, _PACKET_KEYS, "packet")
    pipe = packet.get("pipe")
    if not isinstance(pipe, dict):
        raise ValueError("packet is missing the 'pipe' block")
    extra = _additional(packet)
    propagation = "propagation_buckling" in extra
    _known(pipe, _PIPE_KEYS | {"t2"} if propagation else _PIPE_KEYS, "pipe")
    d = _field(pipe, "diameter", "pipe", positive=True)
    t = _field(pipe, "t", "pipe", positive=True)
    if propagation:
        t2 = _number(pipe.get("t2", t), "pipe.t2", minimum=t)
    f_y = _field(pipe, "SMYS", "pipe", positive=True)
    f_u = _field(pipe, "Fu", "pipe", positive=True)
    e = _field(pipe, "E", "pipe", positive=True)
    ovality_input = _number(pipe.get("ovality", MINIMUM_OVALITY), "pipe.ovality",
                            minimum=0.0)  # fmt: skip
    # collapse_pressure floors f0 at 0.005 (Eq. 5.14): report the value used.
    ovality = max(ovality_input, MINIMUM_OVALITY)
    nu = _number(pipe.get("poisson_ratio", 0.3), "pipe.poisson_ratio", maximum=0.5)
    # DNV-OS-F101 (Oct 2013), Table 5-5: the largest fabrication factor is 1.
    alpha_fab = _number(
        pipe.get("alpha_fab", 1.0), "pipe.alpha_fab", positive=True, maximum=1.0
    )
    # Kept exact for the comparison; rounded for output only.
    tolerance = _exact(packet.get("tolerance", 0.01), "tolerance", positive=True)
    checks = CHECKS + extra

    cases = packet.get("load_cases")
    if not isinstance(cases, list) or not cases:
        raise ValueError("load_cases must be a non-empty list")

    # Validate every case before any capacity is computed.
    parsed = []
    for index, case in enumerate(cases):
        if not isinstance(case, dict):
            raise ValueError(f"load_cases[{index}] must be a mapping")
        name = str(case.get("name", f"case_{index + 1}"))
        _known(case, _CASE_KEYS, name)
        # Pressures stay exact through validation and subtraction.
        p_i = _field(case, "internal_pressure", name, exact=True, minimum=0.0)
        p_e = _field(case, "external_pressure", name, exact=True, minimum=0.0)
        p_min = _exact(case.get("min_internal_pressure", 0),
                       f"{name}.min_internal_pressure", minimum=0.0)  # fmt: skip
        if p_min > p_i:
            raise ValueError(
                f"{name}.min_internal_pressure ({float(p_min)}) exceeds "
                f"internal_pressure ({float(p_i)}); the case itself reaches a "
                "lower internal pressure"
            )
        # Factors stay exact so class matching sees the supplied value.
        factors = _per_check(case, "resistance_factors", name, checks, minimum=1.0)
        submitted = _per_check(case, "submitted", name, checks, minimum=0.0)
        loads = [k for k in LCC_LOADS if k in case]
        if loads and "local_buckling" not in extra:
            raise ValueError(f"{name} gives {loads}; list local_buckling in "
                             "packet.additional_checks to run it")  # fmt: skip
        if "local_buckling" in extra:
            loads = tuple(_field(case, k, name) for k in LCC_LOADS)
        parsed.append((name, p_i, p_e, p_min, factors, submitted, loads))

    p_b = pressure_containment_resistance(d, t, f_y, f_u)
    try:
        p_c = collapse_pressure(
            d, t, f_y, e, ovality=ovality, poisson_ratio=nu, alpha_fab=alpha_fab
        )
    except (OverflowError, ZeroDivisionError) as exc:
        raise ValueError("collapse capacity is not representable") from exc
    for label, capacity in (("pressure containment", p_b), ("collapse", p_c)):
        if not (math.isfinite(capacity) and capacity > 0.0):
            raise ValueError(f"{label} capacity must be finite and positive, "
                             f"got {capacity!r}")  # fmt: skip
    # At extreme scales the cubic solver can lose the physical root. Check
    # its bracket and the residual divided by Pel * Pp² (EPRG 2022, Eq. 3).
    pel = elastic_collapse_pressure(d, t, e, nu)
    pp = plastic_collapse_pressure(d, t, f_y, alpha_fab)
    if not (math.isfinite(pel) and math.isfinite(pp) and p_c <= min(pel, pp)):
        raise ValueError("collapse utilisation requires Pc <= min(Pel, Pp)")
    x, y = p_c / pel, p_c / pp
    residual = (1 - x) * (1 - y * y) - y * ovality * (d / t)
    if not math.isclose(residual, 0.0, abs_tol=1e-9):
        raise ValueError("collapse capacity does not satisfy the collapse cubic")
    if propagation:
        d_over_t, in_range = _propagation_range(d, t2)
        with warnings.catch_warnings():  # reported in the row instead
            warnings.simplefilter("ignore", PropagationValidityWarning)
            p_pr = propagation_pressure(d, t2, f_y, alpha_fab)
        if not (math.isfinite(p_pr) and p_pr > 0.0):
            raise ValueError(f"propagation capacity must be finite and positive, "
                             f"got {p_pr!r}")  # fmt: skip

    rows, exact_ratios = [], []
    m_p = plastic_moment_capacity(d, t, f_y)
    s_p = plastic_axial_capacity(d, t, f_y)
    for name, p_i, p_e, p_min, factors, submitted, loads in parsed:
        # Tool assumption, not a code rule: one safety class per load case.
        # Table 5-3 footnote 4 (high containment taken as medium in location
        # class 1) is not assessed and falls to a screen.
        by_check = {c: _safety_class(c, factors.get(c)) for c in checks}
        classes = set(by_check.values())
        safety_class = classes.pop() if len(classes) == 1 else None
        net = max(p_i - p_e, Fraction(0))
        demands = [
            ("pressure_containment", net, p_b),
            ("collapse", max(p_e - p_min, Fraction(0)), p_c),
        ]
        # Optional checks can disqualify the verdict but cannot remove this test.
        if all(by_check[c] == "low" for c in CHECKS):
            demands.append(("system_pressure_test", net, p_b))
        if propagation:
            demands.append(
                ("propagation_buckling", max(p_e - p_min, Fraction(0)), p_pr)
            )
        if "local_buckling" in extra:
            demands.append(("local_buckling", None, None))
        for check, demand, capacity in demands:
            lcc = (
                (*loads, p_i, p_e, p_min, m_p, s_p, p_b, p_c)
                if check == "local_buckling"
                else None
            )
            row, exact = _row(
                name,
                check,
                demand,
                capacity,
                factors.get(check),
                safety_class,
                submitted.get(check),
                tolerance,
                lcc,
            )
            if check == "propagation_buckling":
                row.update(d_over_t=d_over_t, d_over_t_in_range=in_range)
                if not in_range or "t2" not in pipe:
                    row["basis"] = SCREEN
                if "t2" not in pipe:
                    row["reference"] += ". Missing pipe.t2, screened using pipe.t"
            rows.append(row)
            exact_ratios.append(exact)

    # Rank by the exact ratios: rounded ratios can tie (1.0 and 1.0) while
    # only one exceeds unity. The first exact maximum governs.
    governing = rows[max(range(len(rows)), key=exact_ratios.__getitem__)]
    passes = all(r["passes"] for r in rows)
    factored = all(r["basis"] == FACTORED for r in rows)
    compared = [r for r in rows if r["submitted"] is not None]
    discrepancies = sum(1 for r in compared if r["discrepancy"])
    return {
        "code": code,
        "checks": rows,
        "governing": {k: governing[k] for k in ("case", "check", "utilization")},
        # Physical result: recomputed utilisations against the unity limit.
        "passes": passes,
        "basis": FACTORED if factored else SCREEN,
        # A code pass needs the tabulated factors of one safety class on every
        # check; otherwise None (screen only).
        "code_pass": passes if factored else None,
        # Comparison result, kept apart from the physical result.
        "submitted_checks": len(compared),
        "discrepancies": discrepancies,
        "submission_agrees": (discrepancies == 0) if compared else None,
        "tolerance": float(tolerance),
        "calculation_basis": {
            "code_requested": code,
            "equations": "dnv_os_f101 characteristic resistances: Pb with "
            "fcb = min(fy, fu/1.15); Pc from the collapse cubic",
            "edition_references": "DNV-OS-F101 (2013), also for DNV-ST-F101 input",
            "factor_source": "gamma_m x gamma_SC, DNV-OS-F101 (Oct 2013) "
            "Table 5-2 (p.68) and Table 5-3 (p.69). DNV-ST-F101 ULS factors "
            "per Karamanos (2023), sec. 8.3.1, Table 8.2",
            "clauses_verified": False,
            "assumptions": {
                "fy": "SMYS used unadjusted (no derating, no alpha_U)",
                "safety_class": "tool assumption: one safety class per load "
                "case; the Table 5-3 footnote 4 pair (containment 1.3087 with "
                "collapse 1.449, location class 1) is not assessed and is "
                "reported as a screen",
                "internal_pressure": "p_li, local incidental pressure (Eq. 5.6); "
                "a design pressure under-reads containment by gamma_inc",
                "ovality": ovality,
                "ovality_input": ovality_input,
                "alpha_fab": alpha_fab,
                "poisson_ratio": nu,
                "propagation_buckling": (
                    f"t1 = {t}, t2 = {t2}. Ppr = 35 fy alpha_fab (t2/D)^2.5"
                    if "t2" in pipe else "Missing pipe.t2, screened using pipe.t"
                )
                if propagation
                else None,
                "local_buckling": "Mp, Sp and Pb used without alpha_c or "
                "alpha_p; validity limits of Eq. 5.20 and 5.28 not checked"
                if "local_buckling" in extra
                else None,
            },
        },
    }
