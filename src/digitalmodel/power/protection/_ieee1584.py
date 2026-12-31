"""VCB model, IEEE 1584-2018 §4.2 and equations (1)–(25), kV/kA/mm/s.

Public source for the VCB regression constants and model limits:
https://github.com/LiaungYip/arcflash/tree/2a4bd82c6cbbef533f6d7e8f120e212e91a4f7cf/arcflash/ieee_1584
See cubicle.py, calculation.py, equations.py and tables.py. Clause attribution
assumed from that implementation. No licensed edition was consulted.
"""

from math import log10, sqrt
from sys import float_info
from typing import NamedTuple

from digitalmodel.common import validate


class _Point(NamedTuple):
    arcing_current_ka: float
    incident_energy_j_per_cm2: float
    arc_flash_boundary_mm: float


def _quantity(
    name: str, value: float, low: float = float_info.min, high: float = float_info.max
) -> float:
    try:
        return validate.in_range(name, value, low, high)
    except TypeError as exc:
        raise ValueError(str(exc)) from None


def enclosure_factor(
    voltage: float, width: float, height: float, depth: float
) -> float:
    """Equations (11)–(15). VCB adjusts wide boxes but retains actual height."""
    voltage = _quantity("voltage", voltage, 0.208, 15)
    width = _quantity("width", width, high=1244.6)
    height = _quantity("height", height, high=1244.6)
    depth = _quantity("depth", depth)
    shallow = voltage < 0.6 and max(width, height) < 508 and depth <= 203.2
    if shallow:
        size = 0.03937 * (width + height) / 2
        return 1 / (0.6222 - 0.02556 * size + 0.002222 * size**2)

    width_in = 20 if width < 508 else 0.03937 * width
    if width > 660.4:
        width_in = 26 + (width - 660.4) * (voltage + 4) / (20 * 25.4)
    height_in = 20 if height < 508 else 0.03937 * height
    size = (width_in + height_in) / 2
    return 0.4325 + 0.03441 * size - 0.000302 * size**2


def _reduction(voltage: float) -> float:
    """Multiplier for the reduced arcing current, Eq. (2)."""
    v = voltage
    variation = (
        0.30226
        - 0.12645 * v
        + 0.022366 * v**2
        - 0.0019382 * v**3
        + 8.3137e-5 * v**4
        - 1.4269e-6 * v**5
    )
    return 1 - variation / 2


def _interpolate(v: float, low: float, mid: float, high: float) -> float:
    """Blend the two slopes below 2.7 kV, Eqs. (16)–(24)."""
    upper = mid + (v - 2.7) * (high - mid) / 11.6
    if v >= 2.7:
        return upper
    weight = (v - 0.6) / 2.1
    lower = low + weight * (mid - low)
    return lower + weight * (upper - lower)


def vcb_case(
    voltage: float,
    fault: float,
    gap: float,
    distance: float,
    seconds: float,
    correction: float,
    *,
    reduced: bool,
) -> dict[str, float]:
    """Evaluate one protective-device operating point without rounding."""
    if not isinstance(reduced, bool):
        raise ValueError("reduced must be a boolean")
    voltage = _quantity("voltage", voltage, 0.208, 15)
    if voltage <= 0.6:
        fault = _quantity("fault", fault, 0.5, 106)
        gap = _quantity("gap", gap, 6.35, 76.2)
    else:
        fault = _quantity("fault", fault, 0.2, 65)
        gap = _quantity("gap", gap, 19.05, 254)
    distance = _quantity("distance", distance, 305)
    seconds = _quantity("seconds", seconds)
    correction = _quantity("correction", correction, high=3)
    factor = _reduction(voltage) if reduced else 1.0

    # Eq. (1). The energy regression divides the reference arcing current
    # by fault times the same polynomial. Cancel it before evaluating the ratio.
    i = fault
    low_poly = (
        1.092 + 0.003141 * i - 0.000229 * i**2 + 1.962e-6 * i**3 - 4.783e-9 * i**4
    )
    low_ratio = 10**-0.04287 * i**0.035 * gap**-0.083
    low_arc = i * low_poly * low_ratio
    if voltage <= 0.6:
        # Eq. (25). Reduce the final current only. Eq. (6) still uses the
        # unreduced 600 V reference current in its ratio term.
        low_arc = i / sqrt(1 + (0.6 / voltage) ** 2 * ((i / low_arc) ** 2 - 1))
    else:
        low_ratio *= factor

    def point(arc: float, log_scale: float, exponent: float, decay: float) -> _Point:
        # Eqs. (3)–(10). At each reference voltage E = scale / D**decay.
        # Solve for the 1.2 cal/cm² boundary before voltage interpolation.
        arc *= factor
        # 12.552 J/cm² per 50 ms gives a prefactor of 251.04 per second.
        scale = (251.04 * seconds / correction) * 10**log_scale * arc**exponent
        try:
            energy = scale / distance**decay
        except OverflowError as exc:
            raise ValueError("working_distance_mm exceeds calculation range") from exc
        boundary = (scale / 5.0208) ** (1 / decay)
        return _Point(arc, energy, boundary)

    log_gap = log10(gap)
    low = point(
        low_arc, 0.753364 + 0.566 * log_gap + 1.752636 * low_ratio, 0.957, 1.598
    )
    result = low
    if voltage > 0.6:
        high_poly = (
            0.9729
            - 0.003191 * i
            + 5.482e-5 * i**2
            + 8.346e-7 * i**3
            - 4.186e-8 * i**4
            + 4.556e-10 * i**5
            - 1.557e-12 * i**6
        )
        mid_ratio = 10**0.0065 * i**0.001 * gap**-0.024
        high_ratio = 10**0.005795 * i**0.015 * gap**-0.011
        mid = point(
            i * high_poly * mid_ratio,
            2.40021 + 0.165 * log_gap + 0.354202 * mid_ratio * factor,
            0.9778,
            1.569,
        )
        high = point(
            i * high_poly * high_ratio,
            3.825917 + 0.11 * log_gap - 0.999749 * high_ratio * factor,
            0.99,
            1.568,
        )
        result = _Point(
            *(_interpolate(voltage, *values) for values in zip(low, mid, high))
        )

    return {
        "clearing_time_s": seconds,
        **{
            key: validate.positive(key, value)
            for key, value in result._asdict().items()
        },
    }
