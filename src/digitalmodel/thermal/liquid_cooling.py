"""Liquid-cooling loop screens: coolant flow for a heat load and CDU exchanger duty.

First slice of issue #5826. SI units: heat in W, temperatures in degC, specific
heat in J/(kg K), density in kg/m3. Fluid properties are inputs with no defaults:
the caller states them for the coolant (water, glycol mix) at the loop temperature.

* Coolant flow from the steady energy balance Q = m cp (T_return - T_supply).
* Log mean temperature difference for counterflow and parallel-flow exchangers,
  and the required conductance UA = Q / LMTD (Incropera et al., Fundamentals of
  Heat and Mass Transfer, 7th ed., ch. 11). Crossflow and multipass exchangers
  need a correction factor F and are refused rather than screened as counterflow.
"""

from __future__ import annotations

from dataclasses import dataclass
from math import isfinite, log1p
from numbers import Real
from typing import Literal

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


def _real(name: str, value) -> float:
    """Return a finite float; NumPy integers and floats pass, bool and text do not."""
    if isinstance(value, bool) or not isinstance(value, Real):
        raise ValueError(f"{name} must be a real number, got {value!r}")
    x = float(value)
    if not isfinite(x):
        raise ValueError(f"{name} must be finite, got {value!r}")
    return x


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
    dt = _real("return_c", return_c) - _real("supply_c", supply_c)
    if dt <= 0:
        raise ValueError(f"return_c must be above supply_c, got a rise of {dt!r} K")
    m = q / (_positive("cp_j_kgk", cp_j_kgk) * dt)
    v = m / _positive("density_kg_m3", density_kg_m3)
    return CoolantFlow(delta_t_k=dt, mass_flow_kg_s=m, volume_flow_m3_s=v, volume_flow_lpm=v * 60_000.0)


def log_mean_temperature_difference(
    hot_in_c: float,
    hot_out_c: float,
    cold_in_c: float,
    cold_out_c: float,
    arrangement: Arrangement = "counterflow",
) -> float:
    """LMTD in K for a counterflow or parallel-flow exchanger.

    Refuses a hot side that heats up, a cold side that cools down, and end
    differences that are zero or negative (a temperature cross or an infinite area).
    """
    th_i, th_o = _real("hot_in_c", hot_in_c), _real("hot_out_c", hot_out_c)
    tc_i, tc_o = _real("cold_in_c", cold_in_c), _real("cold_out_c", cold_out_c)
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
            f"end temperature differences must be positive, got {d1!r} K and {d2!r} K "
            "(temperature cross or infinite area)"
        )
    r = (d1 - d2) / d2
    if r == 0:
        return d1
    # (d1 - d2) / ln(d1 / d2) written as d2 r / ln(1 + r) keeps digits when d1 ~ d2.
    return d2 * r / log1p(r)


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
        ua_w_k=q / lmtd,
        approach_k=float(hot_out_c) - float(cold_in_c),
    )
