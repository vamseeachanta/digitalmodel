"""EnergyPlus weather (EPW) reader with psychrometric wet bulb (#8045 item 1).

Reads hourly dry bulb, dew point and station pressure from an EPW file (such as
an NREL TMY3 file) and computes the thermodynamic wet bulb at the station
pressure. ``epw_weather_bins`` hands the result to
:func:`digitalmodel.power.datacenter.cooling_plant_annual.cooling_plant_annual_energy`.

EPW layout (EnergyPlus Auxiliary Programs, "Weather Converter Program", EPW
data dictionary): eight header lines, the first ``LOCATION`` (city, state,
country, source, WMO, latitude, longitude, time zone, elevation) and the eighth
``DATA PERIODS``, whose third field is the records per hour (a file that is
not hourly, 1, is refused, since each row counts as one bin hour); then one row per hour with fields 1-based 7 dry bulb [degC],
8 dew point [degC], 9 relative humidity [%], 10 station pressure [Pa]. The
missing-value codes are 99.9 (dry bulb, dew point), 999 (RH) and 999999
(pressure); a row holding one is rejected, not filled.

Psychrometrics, ASHRAE Handbook - Fundamentals (2017) ch. 1, values and
equation numbers only:

- saturation pressure over ice (eqn 5) and over liquid water (eqn 6), switched
  at the triple point 0.01 degC as PsychroLib does;
- vapour pressure from dew point, pw = pws(Tdp) (eqn 36);
- humidity ratio W = 0.621945 pw / (p - pw) (eqn 20);
- wet bulb Tw solving eqn 33 (Tw >= 0 degC) or eqn 35 (Tw < 0 degC) for the
  humidity ratio, by bisection between dew point and dry bulb.

The coefficients follow PsychroLib 2.5.0 (MIT licence; Meyer and Thevenard
2019, JOSS 4(33) 1137), which implements the same equations. A sea-level fit
such as Stull (2011) is not used: it ignores pressure, and EPW rows carry the
station pressure (82.7 kPa at a 1829 m site).
"""

from __future__ import annotations

import math
from calendar import monthrange
from os import PathLike
from pathlib import Path
from typing import Union

from digitalmodel.common import validate
from digitalmodel.power.datacenter.cooling_plant_annual import bin_hourly_weather

__all__ = [
    "saturation_vapour_pressure_pa",
    "wet_bulb_from_dew_point_c",
    "read_epw",
    "epw_weather_bins",
]

KELVIN_OFFSET = 273.15
TRIPLE_POINT_C = 0.01
EPSILON = 0.621945  # ratio of molar masses, water / dry air (eqn 20)
_TOL_K = 1e-7
_MAX_ITER = 200

# EPW missing-value codes, by 0-based field index.
_MISSING = {6: 99.9, 7: 99.9, 8: 999.0, 9: 999999.0}
_HEADER_LINES = 8


def _finite(name: str, v: str) -> float:
    """Parse a finite EPW number without Python digit separators."""
    try:
        if "_" in v:
            raise ValueError
        x = float(v)
    except ValueError:
        raise ValueError(f"{name} must be a number, got {v!r}") from None
    return validate.finite(name, x)


def saturation_vapour_pressure_pa(t_c: float) -> float:
    """Saturation pressure [Pa] for finite temperatures in [-100, 200] degC.

    ASHRAE (2017) ch. 1 eqn 5 (ice) and 6 (water).
    """
    t = validate.in_range("t_c", t_c, -100, 200)
    tk = t + KELVIN_OFFSET
    if t <= TRIPLE_POINT_C:
        ln_p = (
            -5.6745359e03 / tk
            + 6.3925247
            - 9.677843e-03 * tk
            + 6.2215701e-07 * tk**2
            + 2.0747825e-09 * tk**3
            - 9.484024e-13 * tk**4
            + 4.1635019 * math.log(tk)
        )
    else:
        ln_p = (
            -5.8002206e03 / tk
            + 1.3914993
            - 4.8640239e-02 * tk
            + 4.1764768e-05 * tk**2
            - 1.4452093e-08 * tk**3
            + 6.5459673 * math.log(tk)
        )
    return math.exp(ln_p)


def _humidity_ratio(pw: float, p: float) -> float:
    if pw >= p:
        raise ValueError(f"vapour pressure {pw:g} Pa is not below the total pressure {p:g} Pa")
    return EPSILON * pw / (p - pw)


def _w_from_wet_bulb(db: float, wb: float, p: float) -> float:
    """Use finite dry and wet bulbs in degC and pressure above saturation in Pa."""
    db = validate.finite("dry_bulb_c", db)
    wb = validate.finite("wet_bulb_c", wb)
    p = validate.positive("pressure_pa", p)
    ws = _humidity_ratio(saturation_vapour_pressure_pa(wb), p)
    if wb >= 0.0:  # eqn 33
        return ((2501.0 - 2.326 * wb) * ws - 1.006 * (db - wb)) / (
            2501.0 + 1.86 * db - 4.186 * wb
        )
    # eqn 35
    return ((2830.0 - 0.24 * wb) * ws - 1.006 * (db - wb)) / (
        2830.0 + 1.86 * db - 2.1 * wb
    )


def wet_bulb_from_dew_point_c(
    dry_bulb_c: float, dew_point_c: float, pressure_pa: float
) -> float:
    """Thermodynamic wet bulb [degC] from dry bulb, dew point and total pressure.

    Temperatures must be finite with dew point no higher than dry bulb.
    Total pressure must be finite and exceed the vapour pressure in Pa.
    Bisection on ASHRAE (2017) ch. 1 eqn 33/35 between the dew point and the dry
    bulb, to 1e-7 K. Saturated air (dew point equal to dry bulb) returns the dry bulb.
    """
    db = validate.finite("dry_bulb_c", dry_bulb_c)
    dp = validate.finite("dew_point_c", dew_point_c)
    p = validate.positive("pressure_pa", pressure_pa)
    if dp > db:
        raise ValueError(f"dew point ({dp} degC) exceeds dry bulb ({db} degC)")
    w = _humidity_ratio(saturation_vapour_pressure_pa(dp), p)
    lo, hi = dp, db
    for _ in range(_MAX_ITER):
        if hi - lo <= _TOL_K:
            return 0.5 * (lo + hi)
        mid = 0.5 * (lo + hi)
        if _w_from_wet_bulb(db, mid, p) > w:
            hi = mid
        else:
            lo = mid
    raise ValueError("wet bulb bisection did not converge")  # pragma: no cover


def _text(source: Union[str, PathLike]) -> str:
    if isinstance(source, PathLike) or (
        isinstance(source, str) and "\n" not in source and source.lower().endswith(".epw")
    ):
        return Path(source).read_text(encoding="latin-1")
    if isinstance(source, str):
        return source
    raise TypeError("source must be an EPW path or the EPW text")


def read_epw(source: Union[str, PathLike]) -> dict:
    """Read an EPW file (path or text) into location and hourly lists.

    Supply hourly EPW text or a path with finite numerical fields, a valid
    month and day, hour 1-24 and relative humidity in [0, 110] percent.
    Station pressure must satisfy 31000 < p <= 120000 Pa, following the
    EnergyPlus 26.2 reader (WeatherManager.cc, ReadEPlusWeatherForDay).
    The EPW data dictionary specifies a stricter upper limit of p < 120000 Pa.

    Returns ``{"location": {...}, "month", "day", "hour", "dry_bulb_c",
    "dew_point_c", "relative_humidity_pct", "pressure_pa", "wet_bulb_c"}``,
    each hourly entry a list in file order. A partial year (as in a test
    sample) is read as is; the annual screen warns when hours total under 8760.
    """
    lines = [ln for ln in _text(source).splitlines() if ln.strip()]
    if len(lines) <= _HEADER_LINES or not lines[_HEADER_LINES - 1].upper().startswith(
        "DATA PERIODS"
    ):
        raise ValueError(
            "EPW text must hold eight header lines ending with DATA PERIODS, then hourly rows"
        )
    periods = lines[_HEADER_LINES - 1].split(",")
    try:
        per_hour = int(periods[2])
    except (IndexError, ValueError):
        raise ValueError("EPW DATA PERIODS line must give the records per hour (field 3)") from None
    if per_hour != 1:
        raise ValueError(
            f"EPW DATA PERIODS gives {per_hour} records per hour; only hourly files (1) "
            "are read, since each row counts as one hour in the bins"
        )
    head = lines[0].split(",")
    if head[0].strip().upper() != "LOCATION" or len(head) < 10:
        raise ValueError("EPW line 1 must be LOCATION with 9 fields")
    location = {
        "city": head[1].strip(),
        "state": head[2].strip(),
        "country": head[3].strip(),
        "source": head[4].strip(),
        "wmo": head[5].strip(),
        "latitude_deg": _finite("latitude", head[6]),
        "longitude_deg": _finite("longitude", head[7]),
        "time_zone_h": _finite("time zone", head[8]),
        "elevation_m": _finite("elevation", head[9]),
    }
    out: dict = {
        "location": location,
        "month": [],
        "day": [],
        "hour": [],
        "dry_bulb_c": [],
        "dew_point_c": [],
        "relative_humidity_pct": [],
        "pressure_pa": [],
        "wet_bulb_c": [],
    }
    for n, ln in enumerate(lines[_HEADER_LINES:], start=_HEADER_LINES + 1):
        f = ln.split(",")
        if len(f) < 10:
            raise ValueError(f"EPW line {n} has {len(f)} fields, at least 10 are needed")
        vals = {}
        for i, code in _MISSING.items():
            v = _finite(f"EPW line {n} field {i + 1}", f[i])
            if v >= code:
                raise ValueError(
                    f"EPW line {n} field {i + 1} holds the missing-value code {f[i].strip()}"
                )
            vals[i] = v
        db, dp, rh, p = vals[6], vals[7], vals[8], vals[9]
        if dp > db:
            raise ValueError(f"EPW line {n}: dew point {dp} exceeds dry bulb {db}")
        validate.in_range(
            f"EPW line {n} station pressure (Pa)", p, 31_000, 120_000, low_inclusive=False
        )
        validate.in_range(f"EPW line {n} relative humidity (%)", rh, 0, 110)
        month, day, hour = map(int, f[1:4])
        validate.in_range(f"EPW line {n} month", month, 1, 12)
        # Typical-year records can mix source years. Allow February 29.
        validate.in_range(f"EPW line {n} day", day, 1, monthrange(2000, month)[1])
        validate.in_range(f"EPW line {n} hour", hour, 1, 24)
        out["month"].append(month)
        out["day"].append(day)
        out["hour"].append(hour)
        out["dry_bulb_c"].append(db)
        out["dew_point_c"].append(dp)
        out["relative_humidity_pct"].append(rh)
        out["pressure_pa"].append(p)
        out["wet_bulb_c"].append(wet_bulb_from_dew_point_c(db, dp, p))
    return out


def epw_weather_bins(source: Union[str, PathLike], bin_width_k: float) -> list[dict]:
    """Dry-bulb bins with mean coincident wet bulb from an EPW file, for the annual screen."""
    wx = read_epw(source)
    return bin_hourly_weather(wx["dry_bulb_c"], wx["wet_bulb_c"], bin_width_k)
