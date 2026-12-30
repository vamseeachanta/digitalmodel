"""Liquid-cooling loop screens: coolant flow for a heat load and CDU exchanger duty.

First slice of issue #5826. SI units: heat in W, temperatures in degC, specific
heat in J/(kg K), density in kg/m3. Fluid properties are inputs with no defaults:
the caller states them for the coolant (water, glycol mix) at the loop temperature.

* Coolant flow from the steady energy balance Q = m cp (T_return - T_supply).
* Log mean temperature difference for counterflow and parallel-flow exchangers,
  and the required conductance UA = Q / LMTD (Bergman, Lavine, Incropera and
  DeWitt, Fundamentals of Heat and Mass Transfer, 7th ed., ch. 11). Crossflow and multipass exchangers
  need a correction factor F and are refused rather than screened as counterflow.

Second slice (manifold and pump):

* Branch resistance r = (f L / D + sum K) 8 / (g pi^2 D^4), so that the head loss
  is h = r Q^2 (Darcy-Weisbach with a stated, constant friction factor).
* Parallel branches between one supply and one return header share the head
  loss, so Q_i = Q sqrt(1 / r_i) / sum_j sqrt(1 / r_j). Header losses are not
  modelled: the split is the branch-resistance part of the manifold imbalance.
* Pump hydraulic power rho g Q H and shaft power rho g Q H / eta.
"""

from __future__ import annotations

from dataclasses import dataclass
from math import fsum, isfinite, isinf, log, log1p, pi, sqrt
from numbers import Real
from typing import Iterable, Literal

GRAVITY_M_S2 = 9.80665  # standard gravity

Arrangement = Literal["counterflow", "parallel"]


@dataclass(frozen=True)
class CoolantFlow:
    """Coolant flow that carries a heat load at the stated temperature rise."""

    delta_t_k: float
    mass_flow_kg_s: float
    volume_flow_m3_s: float
    volume_flow_lpm: float


@dataclass(frozen=True)
class ExchangerDuty:
    """Required exchanger conductance for a duty and its four terminal temperatures."""

    arrangement: str
    lmtd_k: float
    ua_w_k: float
    approach_k: float


@dataclass(frozen=True)
class BranchSplit:
    """Flow split between parallel branches that share one head loss."""

    head_loss_m: float
    branch_flows_m3_s: tuple[float, ...]
    imbalance_ratio: float  # largest branch flow / smallest branch flow
    max_deviation: float  # largest |Q_i - Q_mean| / Q_mean


@dataclass(frozen=True)
class PumpPower:
    """Hydraulic and shaft power of a pump at its duty point."""

    hydraulic_power_w: float
    shaft_power_w: float


def _real(name: str, value) -> float:
    """Return a finite float; NumPy integers and floats pass, bool and text do not."""
    if isinstance(value, bool) or not isinstance(value, Real):
        raise ValueError(f"{name} must be a real number, got {value!r}")
    x = float(value)
    if not isfinite(x):
        raise ValueError(f"{name} must be finite, got {value!r}")
    return x


def _temperature(name: str, value: float) -> float:
    t = _real(name, value)
    if t < -273.15:
        raise ValueError(f"{name} must be finite and at or above absolute zero")
    return t


def _finite_result(name: str, value: float) -> float:
    """Refuse a result that overflowed or lost meaning from finite inputs (#7116, F10)."""
    if not isfinite(value):
        raise ValueError(f"{name} is not finite ({value!r}) for these finite inputs")
    return value


def _positive(name: str, value) -> float:
    x = _real(name, value)
    if x <= 0:
        raise ValueError(f"{name} must be positive, got {value!r}")
    return x


def coolant_flow(
    heat_load_w: float,
    supply_c: float,
    return_c: float,
    cp_j_kgk: float,
    density_kg_m3: float,
) -> CoolantFlow:
    """Mass and volume flow that carry ``heat_load_w`` from supply to return temperature."""
    q = _positive("heat_load_w", heat_load_w)
    dt = _finite_result("temperature rise", _temperature("return_c", return_c) - _temperature("supply_c", supply_c))
    if dt <= 0:
        raise ValueError(f"return_c must be above supply_c, got a rise of {dt!r} K")
    m = _finite_result("mass flow", q / (_positive("cp_j_kgk", cp_j_kgk) * dt))
    v = _finite_result("volume flow", m / _positive("density_kg_m3", density_kg_m3))
    _finite_result("volume flow in L/min", v * 60_000.0)
    return CoolantFlow(delta_t_k=dt, mass_flow_kg_s=m, volume_flow_m3_s=v, volume_flow_lpm=v * 60_000.0)


def log_mean_temperature_difference(
    hot_in_c: float,
    hot_out_c: float,
    cold_in_c: float,
    cold_out_c: float,
    arrangement: Arrangement = "counterflow",
) -> float:
    """LMTD in K for a counterflow or parallel-flow exchanger.

    Refuses a hot side that heats up, a cold side that cools down, and terminal
    (end) differences that are zero or negative. A counterflow temperature cross
    with both terminal differences positive (cold outlet above hot outlet, e.g.
    hot 40 -> 30, cold 25 -> 35: both ends 5 K) is valid and is screened.
    """
    th_i, th_o = _temperature("hot_in_c", hot_in_c), _temperature("hot_out_c", hot_out_c)
    tc_i, tc_o = _temperature("cold_in_c", cold_in_c), _temperature("cold_out_c", cold_out_c)
    if th_o >= th_i:
        raise ValueError("hot_out_c must be below hot_in_c")
    if tc_o <= tc_i:
        raise ValueError("cold_out_c must be above cold_in_c")
    if arrangement == "counterflow":
        d1, d2 = th_i - tc_o, th_o - tc_i
    elif arrangement == "parallel":
        d1, d2 = th_i - tc_i, th_o - tc_o
    else:
        raise ValueError(
            f"arrangement must be 'counterflow' or 'parallel', got {arrangement!r}; "
            "crossflow and multipass exchangers need a correction factor F"
        )
    if d1 <= 0 or d2 <= 0:
        raise ValueError(
            f"terminal temperature differences must be positive, got {d1!r} K and {d2!r} K "
            "(a zero difference needs infinite area)"
        )
    # Larger gap first so that r >= 0: with the smaller gap first r rounds towards -1
    # and log1p loses the ratio (review of #5926, point 1).
    _finite_result("terminal temperature difference", d1)
    _finite_result("terminal temperature difference", d2)
    hi, lo = (d1, d2) if d1 >= d2 else (d2, d1)
    r = (hi - lo) / lo
    if r == 0:
        return hi  # equal ends: the 0/0 limit
    if isinf(r):
        # lo is so small (subnormal) that hi / lo overflows; the logs stay finite.
        return _finite_result("LMTD", (hi - lo) / (log(hi) - log(lo)))
    # (hi - lo) / ln(hi / lo) with ln(1 + r) keeps digits when hi ~ lo.
    return _finite_result("LMTD", (hi - lo) / log1p(r))


def cdu_exchanger(
    heat_load_w: float,
    hot_in_c: float,
    hot_out_c: float,
    cold_in_c: float,
    cold_out_c: float,
    arrangement: Arrangement = "counterflow",
) -> ExchangerDuty:
    """Required UA (W/K) and approach temperature for a CDU liquid-to-liquid exchanger.

    The hot side is the technology cooling loop, the cold side the facility water.
    The approach is hot outlet minus cold inlet, the usual CDU rating figure.
    """
    q = _positive("heat_load_w", heat_load_w)
    lmtd = log_mean_temperature_difference(hot_in_c, hot_out_c, cold_in_c, cold_out_c, arrangement)
    return ExchangerDuty(
        arrangement=arrangement,
        lmtd_k=lmtd,
        ua_w_k=_finite_result("UA", q / lmtd),
        approach_k=float(hot_out_c) - float(cold_in_c),
    )


def branch_resistance(
    length_m: float,
    diameter_m: float,
    friction_factor: float,
    minor_loss_k: float,
) -> float:
    """Branch resistance r in s2/m5, so that head loss h = r Q^2 (m, Q in m3/s).

    The Darcy friction factor is an input and is held constant with flow, which
    is exact for fully rough flow and a screening value otherwise.
    """
    length = _positive("length_m", length_m)
    d = _positive("diameter_m", diameter_m)
    f = _positive("friction_factor", friction_factor)
    k = _real("minor_loss_k", minor_loss_k)
    if k < 0:
        raise ValueError(f"minor_loss_k must not be negative, got {minor_loss_k!r}")
    try:
        r = (f * length / d + k) * 8.0 / (GRAVITY_M_S2 * pi**2 * d**4)
    except (ZeroDivisionError, OverflowError):
        r = float("inf")  # D^4 underflowed to zero or a term overflowed
    return _finite_result("branch resistance", r)


def parallel_branch_split(total_flow_m3_s: float, resistances_s2_m5: Iterable[float]) -> BranchSplit:
    """Split ``total_flow_m3_s`` between parallel branches of resistance r_i (h = r_i Q_i^2).

    All branches see the same head loss; header losses are outside this screen.
    """
    q = _positive("total_flow_m3_s", total_flow_m3_s)
    r = [_positive(f"resistances_s2_m5[{i}]", ri) for i, ri in enumerate(resistances_s2_m5)]
    if not r:
        raise ValueError("resistances_s2_m5 must hold at least one branch")
    conductance = [1.0 / sqrt(ri) for ri in r]
    total = fsum(conductance)
    flows = tuple(q * c / total for c in conductance)
    if min(flows) == 0:
        raise ValueError("a branch flow underflowed to zero, so the imbalance ratio is not finite")
    mean = q / len(flows)
    try:
        head = (q / total) ** 2
    except OverflowError:
        head = float("inf")
    return BranchSplit(
        head_loss_m=_finite_result("head loss", head),
        branch_flows_m3_s=flows,
        imbalance_ratio=max(flows) / min(flows),
        max_deviation=max(abs(x - mean) for x in flows) / mean,
    )


def pump_power(flow_m3_s: float, head_m: float, density_kg_m3: float, efficiency: float) -> PumpPower:
    """Hydraulic power rho g Q H and shaft power rho g Q H / eta, in W."""
    eta = _positive("efficiency", efficiency)
    if eta > 1:
        raise ValueError(f"efficiency must be at most 1, got {efficiency!r}")
    hydraulic = (
        _positive("density_kg_m3", density_kg_m3)
        * GRAVITY_M_S2
        * _positive("flow_m3_s", flow_m3_s)
        * _positive("head_m", head_m)
    )
    _finite_result("hydraulic power", hydraulic)
    return PumpPower(hydraulic_power_w=hydraulic, shaft_power_w=_finite_result("shaft power", hydraulic / eta))
