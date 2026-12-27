# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Hydropneumatic TTR tensioner: tension against stroke (#7292).

A direct-acting tensioner holds ``nominal_tension_n`` at the nominal gas
pressure ``p0`` and total gas volume ``V0`` (cylinders plus accumulators).
The effective piston area is ``A = T0 / p0``. A stroke ``s`` that pushes the
piston into the gas sweeps ``A s``, so ``V(s) = V0 - A s``. The gas follows
the polytropic law ``p V^n = constant``, giving

* tension ``T(s) = T0 (V0 / V(s))^n``;
* stiffness ``k(s) = dT/ds = n T(s) A / V(s)``.

Sign convention: positive stroke compresses the gas (tension rises);
negative stroke expands it. The mapping from riser-to-host motion to this
stroke depends on the tensioner arrangement (push-up or pull-up) and is the
caller's. ``n = 1`` is isothermal (Boyle's law); the polytropic exponent, the
gas volume and the pressure are caller inputs. This module holds no
engineering default and no vendor data. SI units throughout.
"""
from __future__ import annotations

import math
from dataclasses import dataclass
from typing import Any

NOT_ESTABLISHED = (
    "Seal friction, hose and valve losses and gas temperature change over time are not established.",
    "Mechanical gain of wire-line or ram arrangements is not established; the tensioner acts directly.",
    "Recoil and single-cylinder-out cases are not established.",
    "The polytropic exponent for a given cycle rate and accumulator is not established; it is a caller input.",
)


def _positive(name: str, value: Any) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(value):
        raise ValueError(f"{name} must be a finite number")
    if value <= 0:
        raise ValueError(f"{name} must be positive")
    return float(value)


def _finite(name: str, value: Any) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(value):
        raise ValueError(f"{name} must be a finite number")
    return float(value)


def _state(stroke_m, nominal_tension_n, nominal_gas_pressure_pa, gas_volume_m3, polytropic_exponent):
    s = _finite("stroke_m", stroke_m)
    t0 = _positive("nominal_tension_n", nominal_tension_n)
    p0 = _positive("nominal_gas_pressure_pa", nominal_gas_pressure_pa)
    v0 = _positive("gas_volume_m3", gas_volume_m3)
    n = _positive("polytropic_exponent", polytropic_exponent)
    area = t0 / p0
    v = v0 - area * s
    if v <= 0 or math.isclose(area * s, v0, rel_tol=1e-15):
        raise ValueError(
            f"stroke {s} m sweeps {area * s:.6g} m^3 and leaves gas volume {v:.6g} m^3; it must stay positive")
    return t0, area, v0, v, n


def tensioner_tension_n(
    stroke_m: float,
    *,
    nominal_tension_n: float,
    nominal_gas_pressure_pa: float,
    gas_volume_m3: float,
    polytropic_exponent: float,
) -> float:
    """Tensioner tension [N] at ``stroke_m`` from nominal (positive compresses the gas)."""
    t0, _, v0, v, n = _state(stroke_m, nominal_tension_n, nominal_gas_pressure_pa,
                             gas_volume_m3, polytropic_exponent)
    return t0 * (v0 / v) ** n


def tensioner_stiffness_n_per_m(
    stroke_m: float,
    *,
    nominal_tension_n: float,
    nominal_gas_pressure_pa: float,
    gas_volume_m3: float,
    polytropic_exponent: float,
) -> float:
    """Tangent stiffness dT/ds [N/m] at ``stroke_m``."""
    t0, area, v0, v, n = _state(stroke_m, nominal_tension_n, nominal_gas_pressure_pa,
                                gas_volume_m3, polytropic_exponent)
    return n * t0 * (v0 / v) ** n * area / v


@dataclass(frozen=True)
class TensionerStrokeResult:
    """Tension band over a stroke range (SI units)."""

    effective_piston_area_m2: float
    stroke_down_m: float
    stroke_up_m: float
    tension_min_n: float
    tension_max_n: float
    stiffness_nominal_n_per_m: float
    not_established: tuple[str, ...] = NOT_ESTABLISHED

    @property
    def tension_ratio(self) -> float:
        """Highest over lowest tension in the stroke range."""
        return self.tension_max_n / self.tension_min_n


def screen_tensioner_stroke(
    *,
    stroke_down_m: float,
    stroke_up_m: float,
    nominal_tension_n: float,
    nominal_gas_pressure_pa: float,
    gas_volume_m3: float,
    polytropic_exponent: float,
) -> TensionerStrokeResult:
    """Tension at both ends of a stroke range that brackets nominal (``down <= 0 <= up``)."""
    down = _finite("stroke_down_m", stroke_down_m)
    up = _finite("stroke_up_m", stroke_up_m)
    if not down <= 0.0 <= up:
        raise ValueError(f"stroke_down_m {down} and stroke_up_m {up} must bracket 0 (down <= 0 <= up)")
    gas = {"nominal_tension_n": nominal_tension_n, "nominal_gas_pressure_pa": nominal_gas_pressure_pa,
           "gas_volume_m3": gas_volume_m3, "polytropic_exponent": polytropic_exponent}
    return TensionerStrokeResult(
        effective_piston_area_m2=_positive("nominal_tension_n", nominal_tension_n)
        / _positive("nominal_gas_pressure_pa", nominal_gas_pressure_pa),
        stroke_down_m=down,
        stroke_up_m=up,
        tension_min_n=tensioner_tension_n(down, **gas),
        tension_max_n=tensioner_tension_n(up, **gas),
        stiffness_nominal_n_per_m=tensioner_stiffness_n_per_m(0.0, **gas),
    )
