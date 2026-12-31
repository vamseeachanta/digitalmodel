# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Liquid-only Cv and inherent-trim screening for tree valves and chokes.

Source: Emerson, Control Valve Handbook, sixth edition (August 2023),
sections 1.4 (Control Valve Functions and Characteristics Terminology) and
5.8 (Sizing Valves for Liquids), particularly 5.8.3 (Calculating the Required
Flow Coefficient). Public source:
https://www.emerson.com/documents/automation/control-valve-handbook-en-3661206.pdf

For turbulent, incompressible liquid without attached fitting corrections:
Q [US gpm] = Cv * sqrt(delta_p [psi] / specific_gravity).
Linear trim: Cv(x)=Cv_full*x. Ideal equal-percentage trim:
Cv(x)=Cv_full*R**(x-1) for x>0; x=0 is a separately assumed tight shutoff.
Installed characteristics, leakage, viscosity corrections, gas, flashing and
multiphase flow are not modelled. Gate and ball valves use supplied effective
Cv values, not an assumed universal trim or loss coefficient.

API 17D / API 6A are equipment-scope references only: their verified edition
and clause locators are unavailable here. No API qualification is asserted.
The liquid choking differential is a REQUIRED caller input, already evaluated
from the fluid vapour pressure and valve recovery data; it has no default.

``liquid_critical_drop`` supplies that differential for a valve without
attached fittings: FL**2 * (P1 - FF*Pv). Source: Fisher, Control Valve
Sourcebook — Oil & Gas (2013), ch. 3, p. 3-5, “Determining Allowable Sizing
Pressure Drop”; US gpm/psi flow basis: p. 3-3, Table 3-2. Public source:
https://www.emerson.com/is/content/emerson/en/final-control/pressure-management/jt-valves/documents/guide-control-valve-sourcebook-oil-gas-fisher-en-135836.pdf
FL and FF are required, independently qualified inputs. This helper accepts
positive unit-interval factors only; it does not determine equipment factors,
viscosity applicability, flashing behaviour or cavitation damage.
``liquid_critical_drop_with_fittings`` is the attached-fittings form,
(FLP/Fp)**2 * (P1 - FF*Pv), same page, with FLP and Fp supplied by the caller.
``liquid_critical_pressure_ratio`` evaluates FF = 0.96 - 0.28*sqrt(Pv/Pc),
ch. 3 p. 3-4; the source's figures 3-1 and 3-2 give the same factor graphically.
``reducer_resistance_coefficient``, ``bernoulli_coefficient``,
``piping_geometry_factor`` and ``combined_recovery_factor`` evaluate K1, K2,
KB, Fp and FLP from fitting coefficients, pp. 3-4–3-5, with N2 = 890 for
inches (Table 3-2, p. 3-3). Fittings other than short concentric reducers
need caller-supplied K values.
"""

from __future__ import annotations

import math
from collections.abc import Sequence
from dataclasses import dataclass
from decimal import Context, Decimal, localcontext

from digitalmodel.common.limits import within_limit
from digitalmodel.common.validate import finite, in_range, non_negative, positive

# Every numeric input of this module is a real scalar (Python or NumPy integer
# or float). Booleans, None, complex, text, dates and masked values raise
# TypeError through digitalmodel.common.validate; NaN and infinities raise
# ValueError. Each function's docstring states its numeric bounds.


def liquid_critical_drop(
    upstream_psi: float,
    vapor_pressure_psi: float,
    recovery_factor: float,
    critical_pressure_ratio: float,
) -> float:
    """Return the no-attached-fittings liquid choking differential in psi.

    Both pressures are absolute; vapor pressure is evaluated at inlet
    temperature and must be below upstream pressure. Supply FL at the valve
    opening and FF from a qualified fluid basis. The helper's input domain is
    positive unit-interval factors, not equipment acceptance limits. Pass the
    result to ``liquid_choke_flow`` for the same inlet and valve condition.

    Fisher (2013), ch. 3 p. 3-5 gives the equation. Attached fittings require
    FLP/Fp instead of FL: use ``liquid_critical_drop_with_fittings``. Invalid inputs or a
    differential that underflows to zero raise ValueError.
    """
    upstream_psi = positive("upstream_psi", upstream_psi)
    vapor_pressure_psi = non_negative("vapor_pressure_psi", vapor_pressure_psi)
    # Unity is the normalized ratio boundary for this helper's input domain,
    # not a qualified valve limit (Fisher 2013, Table 3-1, pp. 3-4–3-5).
    recovery_factor = in_range("recovery_factor", recovery_factor, 0, 1, low_inclusive=False)
    critical_pressure_ratio = in_range(
        "critical_pressure_ratio", critical_pressure_ratio, 0, 1, low_inclusive=False)
    if vapor_pressure_psi >= upstream_psi:
        raise ValueError("vapor pressure must be below upstream pressure")
    # Square and pressure correction: Fisher (2013), ch. 3 p. 3-5,
    # “Determining Allowable Sizing Pressure Drop”, no-attached-fittings case.
    corrected_pressure = upstream_psi - critical_pressure_ratio * vapor_pressure_psi
    # Evaluate FL * (FL * pressure) to retain representable final values when
    # FL squared alone underflows; algebraically identical to the cited square.
    critical_drop = recovery_factor * (recovery_factor * corrected_pressure)
    return positive("critical_drop", critical_drop)


def liquid_critical_drop_with_fittings(
    upstream_psi: float,
    vapor_pressure_psi: float,
    combined_recovery_factor: float,
    piping_geometry_factor: float,
    critical_pressure_ratio: float,
) -> float:
    """Return the attached-fittings liquid choking differential in psi.

    Fisher (2013), ch. 3 p. 3-5: (FLP/Fp)**2 * (P1 - FF*Pv). Pressures are
    absolute and vapor pressure must be below upstream pressure. FLP and Fp
    are required inputs, already evaluated (pp. 3-4–3-5); this helper does
    not compute them. Domain: P1 > 0, Pv >= 0, FLP, Fp and FF in (0, 1].
    A factor within rel_tol=1e-9 above unity counts as unity. Fp above unity
    (a net negative fitting loss sum) is outside this domain.
    The quotient FLP/Fp is not bounded. Invalid inputs or a differential that
    underflows to zero raise ValueError.
    """
    upstream_psi = positive("upstream_psi", upstream_psi)
    vapor_pressure_psi = non_negative("vapor_pressure_psi", vapor_pressure_psi)
    factors = []
    for name, value in (("combined_recovery_factor", combined_recovery_factor),
                        ("piping_geometry_factor", piping_geometry_factor),
                        ("critical_pressure_ratio", critical_pressure_ratio)):
        value = finite(name, value)
        # A factor within rel_tol=1e-9 above unity counts as on the limit.
        if value > 1 and math.isclose(value, 1, rel_tol=1e-9):
            value = 1.0
        factors.append(in_range(name, value, 0, 1, low_inclusive=False))
    combined_recovery_factor, piping_geometry_factor, critical_pressure_ratio = factors
    if vapor_pressure_psi >= upstream_psi:
        raise ValueError("vapor pressure must be below upstream pressure")
    quotient = combined_recovery_factor / piping_geometry_factor
    corrected_pressure = upstream_psi - critical_pressure_ratio * vapor_pressure_psi
    return positive("critical_drop", quotient * (quotient * corrected_pressure))


def liquid_critical_pressure_ratio(vapor_pressure_psi: float,
                                   critical_pressure_psi: float) -> float:
    """Estimate FF = 0.96 - 0.28*sqrt(Pv/Pc) (Fisher 2013, ch. 3 p. 3-4).

    Both pressures are absolute in the same unit. Domain: Pc > 0 and
    0 <= Pv <= Pc; a Pv within rel_tol=1e-9 above Pc counts as Pv = Pc.
    The source also gives FF as figures 3-1 and 3-2; this is the equation.
    """
    vapor_pressure_psi = non_negative("vapor_pressure_psi", vapor_pressure_psi)
    critical_pressure_psi = positive("critical_pressure_psi", critical_pressure_psi)
    ratio = vapor_pressure_psi / critical_pressure_psi
    if ratio > 1:
        if not math.isclose(vapor_pressure_psi, critical_pressure_psi, rel_tol=1e-9):
            raise ValueError("vapor pressure must not exceed critical pressure")
        ratio = 1.0
    return 0.96 - 0.28 * math.sqrt(ratio)


N2_INCH = 890.0  # Fisher (2013), Table 3-2, p. 3-3: N2 with d in inches.


def _pipe_ratio(valve_size: float, pipe_id: float) -> float:
    """Return d/D for a pipe no smaller than the valve; d/D within 1e-9 of 1 is 1."""
    valve_size = positive("valve_size", valve_size)
    pipe_id = positive("pipe_id", pipe_id)
    if math.isclose(valve_size, pipe_id, rel_tol=1e-9):
        return 1.0
    if pipe_id < valve_size:
        raise ValueError("pipe diameter must not be below the valve size")
    return valve_size / pipe_id


def reducer_resistance_coefficient(valve_size: float, pipe_id: float,
                                   position: str) -> float:
    """Return K of a short concentric reducer (Fisher 2013, ch. 3 p. 3-4).

    Inlet reducer K1 = 0.5*(1 - (d/D)**2)**2; outlet K2 = 1.0*(1 - (d/D)**2)**2.
    Domain: d > 0 and D >= d in the same length unit (D within rel_tol=1e-9
    below d counts as D = d, giving 0); position is "inlet" or "outlet".
    """
    ratio = _pipe_ratio(valve_size, pipe_id)
    if not isinstance(position, str):
        raise TypeError("position must be text")
    weights = {"inlet": 0.5, "outlet": 1.0}
    if position not in weights:
        raise ValueError('position must be "inlet" or "outlet"')
    return weights[position] * (1 - ratio**2) ** 2


def bernoulli_coefficient(valve_size: float, pipe_id: float) -> float:
    """Return KB = 1 - (d/D)**4 (Fisher 2013, ch. 3 p. 3-4).

    Domain as ``reducer_resistance_coefficient``. KB1 and KB2 cancel when the
    inlet and outlet pipes are the same size.
    """
    return 1 - _pipe_ratio(valve_size, pipe_id) ** 4


def _fitting_factor(k_name: str, k: float, cv: float, valve_size_in: float,
                    recovery_factor: float = 1.0) -> float:
    """Evaluate the common fitting equation with FL = 1 for Fp."""
    coefficient = non_negative(k_name, k)
    if coefficient == 0 and k != 0:
        raise ValueError(f"{k_name} underflows to zero")
    cv = positive("cv", cv)
    valve_size_in = positive("valve_size_in", valve_size_in)
    recovery_factor = finite("recovery_factor", recovery_factor)
    if recovery_factor > 1 and math.isclose(recovery_factor, 1, rel_tol=1e-9):
        recovery_factor = 1.0
    recovery_factor = in_range("recovery_factor", recovery_factor, 0, 1,
                               low_inclusive=False)
    if coefficient == 0:
        return recovery_factor
    # The loss can exceed float range even when the final factor fits.
    # Keep the full exponent range through the reciprocal square root.
    with localcontext(Context(prec=40)):
        cv_per_area = Decimal.from_float(cv) / Decimal.from_float(valve_size_in) ** 2
        loss = Decimal.from_float(coefficient) * cv_per_area**2 / Decimal.from_float(N2_INCH)
        inverse_square = loss + 1 / Decimal.from_float(recovery_factor) ** 2
        return positive("fitting factor", float(1 / inverse_square.sqrt()))


def piping_geometry_factor(sum_k: float, cv: float, valve_size_in: float) -> float:
    """Return Fp = [1 + (SK/N2)*(Cv/d**2)**2]**-0.5 (Fisher 2013, ch. 3 p. 3-4).

    SK = K1 + K2 + KB1 - KB2; Cv at full travel; d in inches, N2 = 890.
    Domain: SK >= 0, Cv > 0, d > 0, so 0 < Fp <= 1; SK = 0 gives Fp = 1. A net
    negative SK (Fp above unity) is outside ``liquid_critical_drop_with_fittings``.
    A nonzero SK or result that underflows to zero raises ValueError.
    """
    return _fitting_factor("sum_k", sum_k, cv, valve_size_in)


def combined_recovery_factor(recovery_factor: float, inlet_k: float, cv: float,
                             valve_size_in: float) -> float:
    """Return FLP = [(KI/N2)*(Cv/d**2)**2 + 1/FL**2]**-0.5 (Fisher 2013, p. 3-5).

    KI = K1 + KB1 of the inlet fittings; FL is the valve's no-fittings
    recovery factor; Cv at full travel; d in inches, N2 = 890. Equivalently,
    FL/sqrt(1 + FL**2*(KI/N2)*(Cv/d**2)**2), so KI = 0
    returns FL. Domain: FL in (0, 1] (within rel_tol=1e-9 above 1 counts as 1),
    KI >= 0, Cv > 0, d > 0. A nonzero KI or result that underflows to zero
    raises ValueError.
    """
    return _fitting_factor("inlet_k", inlet_k, cv, valve_size_in, recovery_factor)


def trim_cv(full_open_cv: float, opening: float, characteristic: str,
            rangeability: float | None = None) -> float:
    """Return ideal inherent Cv at fractional travel, with tight shutoff.

    Domain: full_open_cv > 0, 0 <= opening <= 1, characteristic "linear" or
    "equal-percentage"; equal-percentage needs a finite rangeability > 1.
    A supplied rangeability is checked for linear trim too, though unused.
    """
    full_open_cv = positive("full_open_cv", full_open_cv)
    opening = in_range("opening", opening, 0, 1)
    if not isinstance(characteristic, str):
        raise TypeError("characteristic must be text")
    if characteristic not in ("linear", "equal-percentage"):
        raise ValueError("opening or characteristic is invalid")
    if rangeability is not None:
        rangeability = positive("rangeability", rangeability)
    if characteristic == "linear":
        return full_open_cv * opening
    if rangeability is None or rangeability <= 1:
        raise ValueError("equal-percentage trim requires rangeability > 1")
    coefficient: float = full_open_cv * rangeability**(opening - 1) if opening else 0.0
    return coefficient


def valve_pressure_drop(flow_gpm: float, cv: float, specific_gravity: float) -> float:
    """Return the liquid loss in psi from effective Cv and US gpm.

    Domain: flow_gpm >= 0, cv >= 0 (zero is a closed valve), specific_gravity > 0.
    """
    flow_gpm = non_negative("flow_gpm", flow_gpm)
    cv = non_negative("cv", cv)
    specific_gravity = positive("specific_gravity", specific_gravity)
    if cv == 0:
        if flow_gpm:
            raise ValueError("a closed valve cannot pass nonzero flow")
        return 0.0
    return specific_gravity * (flow_gpm / cv)**2


def series_pressure_drop(flow_gpm: float, valve_cvs: tuple[float, ...],
                         specific_gravity: float) -> float:
    """Sum gate or ball valve losses in a series path at the same liquid rate.

    Domain: as ``valve_pressure_drop``; valve_cvs is a sequence of Cv values.
    """
    flow_gpm = non_negative("flow_gpm", flow_gpm)
    specific_gravity = positive("specific_gravity", specific_gravity)
    if isinstance(valve_cvs, (str, bytes)) or not isinstance(valve_cvs, Sequence):
        raise TypeError("valve_cvs must be a sequence of Cv values")
    return sum(valve_pressure_drop(flow_gpm, cv, specific_gravity) for cv in valve_cvs)


@dataclass(frozen=True)
class ChokeFlow:
    """Liquid rate, capped differential and critical/subcritical regime."""

    flow_gpm: float
    effective_drop_psi: float
    regime: str


def liquid_choke_flow(upstream_psi: float, downstream_psi: float, cv: float,
                      specific_gravity: float, critical_drop_psi: float) -> ChokeFlow:
    """Limit liquid flow using the supplied choking differential in psi.

    Pressures are absolute and must be nonnegative; the downstream pressure
    cannot exceed the upstream pressure. Reverse flow is outside this model.
    """
    upstream_psi = non_negative("upstream_psi", upstream_psi)
    downstream_psi = non_negative("downstream_psi", downstream_psi)
    cv = non_negative("cv", cv)
    specific_gravity = positive("specific_gravity", specific_gravity)
    critical_drop_psi = positive("critical_drop_psi", critical_drop_psi)
    drop = upstream_psi - downstream_psi
    if drop < 0:
        raise ValueError("reverse pressure gradient is outside this model")
    effective = min(drop, critical_drop_psi)
    regime = "critical" if within_limit(critical_drop_psi, drop) else "subcritical"
    return ChokeFlow(cv * math.sqrt(effective / specific_gravity), effective, regime)
