"""Ahead thrust against tug speed by ROM 3.1-99 Figure 5.05 (issue 7718).

Source: Puertos del Estado, ROM 3.1-99 *Proyecto de la configuración marítima
de los puertos; canales de acceso y áreas de flotación* (Spanish edition, free
PDF from puertos.es), Figure 5.05, p. 154: *Fuerzas de empuje a proa en
función de la velocidad (para un remolcador de 2.000 CV)*. 5.4.4 (p. 159)
refers to these curves for the pull at speeds other than zero.

The figure plots ahead thrust in percent against tug speed in percent for six
propulsion systems: 1 fixed pitch, 2 controllable pitch, 3 fixed pitch with
nozzle, 4 controllable pitch with nozzle, 5 Schottel, 6 Voith-Schneider. The
values below were read from the scanned figure (300 ppi image in the PDF) by
locating the grid (10 % per cell on both axes) and the centre of each curve's
line, as the median over the image columns within 1.5 % speed of each station.

Reading limits:

* 0 to 55 % speed: the six curves are separate (``CURVES``). Reading
  uncertainty is taken as 1.0 percentage point of thrust. Curve 6 has a dash
  gap at 35 %, so it has no station there.
* above 55 % to below 90 % speed: the curves bunch and cross within the line
  widths; which line is which is not resolved. Only the band from the lowest
  to the highest line is given (``BAND``), and no single-curve value.
* 90 to 100 % speed: the curves meet at about 30 % thrust at 90 % speed and
  follow one line to zero thrust at 100 % speed (``COMMON``).

The 100 % thrust mark falls at the start of curve 1 (fixed pitch), read as
99.7 %. The figure does not state the reference speed for 100 %; thrust is
zero there, which fits the free-running speed, but that is not established
by the figure. The curves are for a 2000 CV tug only. They give ahead
thrust; push capacity in push mode is not established by this source.
"""

from __future__ import annotations

import math

REFERENCE = "Puertos del Estado ROM 3.1-99 (Spanish edition): Figure 5.05, p. 154"

#: Figure 5.05 legend (Spanish) by curve key.
LEGEND = {
    "fixed_pitch": "1. Hélices de paso fijo",
    "controllable_pitch": "2. Hélices de paso variable",
    "fixed_pitch_nozzle": "3. Hélices de paso fijo con tobera",
    "controllable_pitch_nozzle": "4. Hélices de paso variable con tobera",
    "schottel": "5. Sistema Schottel",
    "voith_schneider": "6. Sistema Voith-Schneider",
}

PROPELLERS = tuple(LEGEND)

#: Digitised separate curves: (speed %, thrust %) from 0 to 55 % speed.
CURVES = {
    "fixed_pitch": ((0, 99.7), (5, 98.5), (10, 97.4), (15, 95.9), (20, 94.1), (25, 92.1),
                    (30, 89.4), (35, 87.2), (40, 84.4), (45, 81.4), (50, 77.9), (55, 74.0)),
    "controllable_pitch": ((0, 107.3), (5, 105.9), (10, 104.7), (15, 102.6), (20, 100.9),
                           (25, 98.6), (30, 95.7), (35, 93.4), (40, 89.2), (45, 86.4),
                           (50, 83.3), (55, 78.4)),
    "fixed_pitch_nozzle": ((0, 116.9), (5, 114.7), (10, 112.0), (15, 110.4), (20, 106.7),
                           (25, 104.3), (30, 101.4), (35, 96.9), (40, 93.5), (45, 89.5),
                           (50, 84.3), (55, 79.1)),
    "controllable_pitch_nozzle": ((0, 125.1), (5, 122.6), (10, 120.6), (15, 117.4),
                                  (20, 114.2), (25, 111.4), (30, 107.9), (35, 104.3),
                                  (40, 101.0), (45, 96.4), (50, 90.6), (55, 85.8)),
    "schottel": ((0, 89.8), (5, 88.6), (10, 87.9), (15, 86.2), (20, 84.2), (25, 83.2),
                 (30, 81.0), (35, 78.2), (40, 75.2), (45, 73.5), (50, 70.5), (55, 66.3)),
    "voith_schneider": ((0, 82.2), (5, 81.6), (10, 81.0), (15, 80.5), (20, 79.0), (25, 77.7),
                        (30, 75.7), (40, 72.5), (45, 69.5), (50, 67.0), (55, 63.9)),
}

#: Reading uncertainty of the separate curves, percentage points of thrust.
CURVE_UNCERTAINTY_PERCENT = 1.0

#: Band of all lines where they bunch: (speed %, lowest %, highest %). The
#: 55 % row is the spread of the separate curves; the 90 % row is the meeting point.
BAND = ((55, 63.9, 85.8), (60, 61.0, 81.2), (62.5, 58.5, 78.4), (65, 56.6, 74.5),
        (67.5, 55.8, 72.0), (70, 52.2, 68.7), (72.5, 50.9, 65.1), (75, 47.6, 60.7),
        (77.5, 45.2, 57.5), (80, 42.2, 53.0), (82.5, 39.3, 48.7), (85, 36.2, 43.6),
        (87.5, 32.8, 37.7), (90, 29.9, 29.9))

#: One line for all propulsion systems: (speed %, thrust %).
COMMON = ((90, 29.9), (92.5, 25.4), (95, 19.2), (97.5, 12.3), (100, 0.0))

#: Reading uncertainty of the common line, percentage points of thrust.
COMMON_UNCERTAINTY_PERCENT = 1.5

_GAPS = (
    "Figure 5.05 is drawn for a 2000 CV tug; other powers are not covered by the figure",
    "the reference speed for 100 % is not stated in the figure (thrust is zero there): "
    "not established",
    "the curves give ahead thrust; push in push mode and thrust in other directions are "
    "not established by this source",
)


def _interp(pts, x: float) -> float:
    for (x0, y0), (x1, y1) in zip(pts, pts[1:]):
        if x0 <= x <= x1:
            return y0 + (x - x0) / (x1 - x0) * (y1 - y0)
    raise AssertionError("unreachable")  # pragma: no cover


def _fraction(value) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        raise ValueError(f"speed_fraction must be a number, got {value!r}")
    v = float(value)
    if not math.isfinite(v) or not 0.0 <= v <= 1.0:
        raise ValueError(f"speed_fraction must be within 0 to 1, got {value!r}")
    return v


def _bollard_pull(value):
    if value is None:
        return None
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        raise ValueError(f"bollard_pull_t must be a number, got {value!r}")
    v = float(value)
    if not math.isfinite(v) or v <= 0:
        raise ValueError(f"bollard_pull_t must be positive and finite, got {value!r}")
    return v


def ahead_thrust_at_speed(*, propeller: str, speed_fraction: float,
                          bollard_pull_t: float | None = None) -> dict:
    """Figure 5.05 ahead thrust at a tug speed, for one propulsion system.

    Args:
        propeller: a ``PROPELLERS`` key: ``fixed_pitch``, ``controllable_pitch``,
            ``fixed_pitch_nozzle``, ``controllable_pitch_nozzle``, ``schottel``
            or ``voith_schneider`` (the same keys as ``bollard_pull_from_brake_power``).
        speed_fraction: tug speed as a fraction of the figure's 100 % speed, 0 to 1.
        bollard_pull_t: optional bollard pull of the tug at zero speed, t.

    Returns:
        Dict with the thrust in percent of the figure's 100 % mark, the
        fraction of the curve's own zero-speed value, the thrust in t when
        ``bollard_pull_t`` is given, the reading uncertainty, status
        (``digitised``, ``band`` or ``common``), the band where the curves are
        not resolved, references and gaps. In the band the single-curve values
        are ``None``.
    """
    if propeller not in CURVES:
        raise ValueError(f"propeller must be one of {sorted(CURVES)}, got {propeller!r}")
    # Rounded so that station fractions such as 0.55 (55.00000000000001 after
    # the product) land on their station and not in the next range.
    x = round(_fraction(speed_fraction) * 100.0, 9)
    bp = _bollard_pull(bollard_pull_t)
    curve = CURVES[propeller]
    start = curve[0][1]
    out: dict = {
        "propeller": propeller,
        "legend": LEGEND[propeller],
        "speed_percent": x,
        "zero_speed_thrust_percent": start,
        "band_percent": None,
        "references": [REFERENCE],
        "gaps": list(_GAPS),
    }
    if x <= curve[-1][0]:
        pct, unc, status = _interp(curve, x), CURVE_UNCERTAINTY_PERCENT, "digitised"
    elif x >= COMMON[0][0]:
        pct, unc, status = _interp(COMMON, x), COMMON_UNCERTAINTY_PERCENT, "common"
    else:
        lo = _interp([(s, a) for s, a, _ in BAND], x)
        hi = _interp([(s, b) for s, _, b in BAND], x)
        out.update(thrust_percent=None, fraction_of_own_bollard_pull=None, thrust_t=None,
                   uncertainty_percent=None, band_percent=(lo, hi), status="band")
        out["gaps"].append("from 55 % to 90 % speed the six curves bunch and cross within "
                           "the line widths: the single-curve value is not resolved; "
                           "band_percent spans the lowest to the highest line")
        return out
    frac = pct / start
    out.update(
        thrust_percent=pct,
        fraction_of_own_bollard_pull=frac,
        thrust_t=None if bp is None else bp * frac,
        uncertainty_percent=unc,
        status=status,
    )
    return out
