"""VCB, VOA and HOA model, IEEE 1584-2018 §4.2 and equations (1)–(25), kV/kA/mm/s.

Public source for the regression constants (Tables 1–5 values) and model limits:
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


# Regression constants per electrode configuration. "reduction" is Table 2
# (V**6 to V**0). Each reference voltage holds the arcing-current row of
# Table 1 (k1, k2, k3 and the current polynomial k4..k10, I**6 to I**0) and
# the energy row of Tables 3-5 (k1, k2, k3, k11, k12, k13). The energy
# tables repeat the Table 1 polynomial, so it is held once.
# fmt: off
_VCB_LV = (0, 0, -4.783e-9, 1.962e-6, -0.000229, 0.003141, 1.092)
_VCB_HV = (-1.557e-12, 4.556e-10, -4.186e-8, 8.346e-7, 5.482e-5, -0.003191, 0.9729)
_HOA_LV = (0, 0, -3.895e-9, 1.641e-6, -0.000197, 0.002615, 1.1)
_HOA_HV = (0, 0, 7.859e-10, -1.914e-7, -9.128e-6, -0.0007, 0.9981)
_COEFFICIENTS = {
    "VCB": {
        "reduction": (0, -1.4269e-6, 8.3137e-5, -0.0019382, 0.022366, -0.12645, 0.30226),
        0.6: ((-0.04287, 1.035, -0.083, _VCB_LV), (0.753364, 0.566, 1.752636, 0, -1.598, 0.957)),
        2.7: ((0.0065, 1.001, -0.024, _VCB_HV), (2.40021, 0.165, 0.354202, 0, -1.569, 0.9778)),
        14.3: ((0.005795, 1.015, -0.011, _VCB_HV), (3.825917, 0.11, -0.999749, 0, -1.568, 0.99)),
    },
    "VOA": {
        "reduction": (9.5606e-7, -5.1543e-5, 0.0011161, -0.01242, 0.075125, -0.23584, 0.33696),
        0.6: ((0.043785, 1.04, -0.18, _VCB_LV), (0.679294, 0.746, 1.222636, 0, -1.598, 0.997)),
        2.7: ((-0.02395, 1.006, -0.0188, _VCB_HV), (3.880724, 0.105, -1.906033, 0, -1.515, 1.115)),
        14.3: ((0.005371, 1.0102, -0.029, _VCB_HV), (3.405454, 0.12, -0.93245, 0, -1.534, 0.979)),
    },
    "HOA": {
        "reduction": (0, -3.1555e-6, 0.0001682, -0.0034607, 0.034124, -0.1599, 0.34629),
        0.6: ((0.111147, 1.008, -0.24, _HOA_LV), (3.470417, 0.465, -0.261863, 0, -1.99, 1.04)),
        2.7: ((0.000435, 1.006, -0.038, _HOA_HV), (3.616266, 0.149, -0.761561, 0, -1.639, 1.078)),
        14.3: ((0.000904, 0.999, -0.02, _HOA_HV), (2.04049, 0.177, 1.005092, -0.05, -1.633, 1.151)),
    },
}
# fmt: on
OPEN_AIR = ("VOA", "HOA")


def _polynomial(coefficients: tuple[float, ...], x: float) -> float:
    """Horner evaluation, highest power first."""
    total = 0.0
    for c in coefficients:
        total = total * x + c
    return total


def _interpolate(v: float, low: float, mid: float, high: float) -> float:
    """Blend the two slopes below 2.7 kV, Eqs. (16)–(24)."""
    upper = mid + (v - 2.7) * (high - mid) / 11.6
    if v >= 2.7:
        return upper
    weight = (v - 0.6) / 2.1
    lower = low + weight * (mid - low)
    return lower + weight * (upper - lower)


def arc_case(
    voltage: float,
    fault: float,
    gap: float,
    distance: float,
    seconds: float,
    correction: float,
    *,
    config: str,
    reduced: bool,
) -> dict[str, float]:
    """Evaluate one protective-device operating point without rounding.

    config is VCB, VOA or HOA. Open air (VOA, HOA) takes correction 1.
    """
    if not isinstance(reduced, bool):
        raise ValueError("reduced must be a boolean")
    if not isinstance(config, str) or config not in _COEFFICIENTS:
        raise ValueError("config must be VCB, VOA or HOA")
    table = _COEFFICIENTS[config]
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
    if config in OPEN_AIR and correction != 1:
        raise ValueError("correction must be 1 for open-air config")
    # Eq. (2). Multiplier for the reduced arcing current.
    factor = 1 - _polynomial(table["reduction"], voltage) / 2 if reduced else 1.0
    i = fault
    log_gap = log10(gap)

    def ratio(v: float) -> tuple[float, float]:
        """Eq. (1) as bolted current x polynomial x ratio; returns both parts."""
        k1, k2, k3, poly = table[v][0]
        return i * _polynomial(poly, i), 10**k1 * i ** (k2 - 1) * gap**k3

    def point(v: float, arc: float, current_ratio: float) -> _Point:
        # Eqs. (3)–(10). The energy regression divides the reference arcing
        # current by fault times the same polynomial, so only the ratio remains.
        # At each reference voltage E = scale / D**decay. Solve for the
        # 1.2 cal/cm² boundary before voltage interpolation.
        e1, e2, e3, k11, k12, k13 = table[v][1]
        arc *= factor
        log_scale = e1 + e2 * log_gap + e3 * current_ratio + k11 * log10(i)
        # 12.552 J/cm² per 50 ms gives a prefactor of 251.04 per second.
        scale = (251.04 * seconds / correction) * 10**log_scale * arc**k13
        try:
            energy = scale / distance**-k12
        except OverflowError as exc:
            raise ValueError("working_distance_mm exceeds calculation range") from exc
        boundary = (scale / 5.0208) ** (-1 / k12)
        return _Point(arc, energy, boundary)

    base, low_ratio = ratio(0.6)
    low_arc = base * low_ratio
    if voltage <= 0.6:
        # Eq. (25). Reduce the final current only. Eq. (6) still uses the
        # unreduced 600 V reference current in its ratio term.
        low_arc = i / sqrt(1 + (0.6 / voltage) ** 2 * ((i / low_arc) ** 2 - 1))
        result = point(0.6, low_arc, low_ratio)
    else:
        points = []
        for v in (0.6, 2.7, 14.3):
            base, r = ratio(v)
            points.append(point(v, base * r, r * factor))
        result = _Point(*(_interpolate(voltage, *values) for values in zip(*points)))

    return {
        "clearing_time_s": seconds,
        **{
            key: validate.positive(key, value)
            for key, value in result._asdict().items()
        },
    }
