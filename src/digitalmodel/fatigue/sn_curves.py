"""
DNV-RP-C203 (2011) S-N Curve Library

Provides all detail categories from DNV-RP-C203 (October 2011) Table 2-1
(in air), with environment adjustments for seawater with cathodic
protection (Table 2-2) and free corrosion (Table 2-3). The values were
checked against the 2011 edition only; the 2021 edition, whose layout puts
free corrosion in Table 2-4 (see :mod:`digitalmodel.fatigue.c203_editions`),
was not checked (#1588).

Values come from :mod:`digitalmodel.fatigue.c203_sn_tables`, verified
against the 2011 edition, Tables 2-1 to 2-3 (#2165):

* in air: knee at ND = 1e7 cycles, m2 = 5 beyond it;
* seawater with CP: knee at ND = 1e6 cycles, m2 = 5 beyond it;
* free corrosion: single slope m = 3.0 for every class (B1 and B2 included),
  no knee and no fatigue limit.

Uses pyLife's WoehlerCurve for cycle calculations. pyLife anchors both
segments at one knee (SD, ND). SD = 10^((log_a1 - log10(ND)) / k_1) is
where the first segment reaches the tabulated knee cycles; where the table's
rounded log a2 lies below the value rebuilt from that knee, ND is lowered so
that the life is never longer than either tabulated segment (see
:func:`_knee_cycles_on_safe_side`, #5433).
"""

import pandas as pd
from pylife.materiallaws.woehlercurve import WoehlerCurve

from . import c203_sn_tables as _c203
from ._deterministic import deterministic_log10, deterministic_power

# ── DNV-RP-C203 Table 2-1: In-Air S-N Curves ──────────────────────
# Each entry: k_1, log_a1 (for N <= ND), k_2, log_a2 (for N > ND), ND
# SD is computed as 10^((log_a1 - log10(ND)) / k_1)

_ND = _c203.N_KNEE_AIR  # Knee point, in air
_ND_SEAWATER_CP = _c203.N_KNEE_SEAWATER_CP  # Knee point, seawater with CP

_RAW_CURVES = {
    name: {"k_1": p.m1, "log_a1": p.log_a1_air, "k_2": p.m2, "log_a2": p.log_a2}
    for name, p in _c203.BILINEAR.items()
}

# ── Seawater with Cathodic Protection (DNV-RP-C203 Table 2-2) ─────
# Same slopes and second segment as in air; reduced first-segment intercept
# and the knee at 1e6 cycles.
_SEAWATER_CP_ADJUSTMENTS = {
    name: {"log_a1": p.log_a1_cp, "log_a2": p.log_a2}
    for name, p in _c203.BILINEAR.items()
}

# ── Free Corrosion (DNV-RP-C203 Table 2-4, 2021 layout; values verified
# against 2011 Table 2-3) ─────────────────────────────────────────
# Single slope m = 3.0 for every class: k_2 = k_1, no endurance limit.
_FREE_CORROSION_LOG_A = {name: fc.log_a for name, fc in _c203.FREE_CORROSION.items()}


def _compute_sd(log_a1: float, k_1: float, nd: float) -> float:
    """Compute endurance stress SD at the knee point ND.

    Evaluated without libm so SD has the same bits on every CPU.
    """
    return deterministic_power(10.0, (log_a1 - deterministic_log10(nd)) / k_1)


# Relative difference below which the tabulated log a2 and the one rebuilt
# from the knee are taken as equal (the table gives log a2 to 3 decimals; a
# real offset is at least 1e-4 relative).
_KNEE_TOLERANCE = 1e-9


def _knee_cycles_on_safe_side(log_a2: float, k_2: float, sd: float, nd: float) -> float:
    """Knee cycles that keep a pyLife curve on or below both tabulated segments.

    A ``WoehlerCurve`` holds one knee (SD, ND) and rebuilds the second
    intercept from it: log a2' = log10(ND) + k_2 log10(SD). DNV-RP-C203 (2011)
    Tables 2-1 and 2-2 round log a2 to three decimals, so for B1, B2, C1, D,
    F, F3 and W1 the rebuilt value is up to 0.000667 higher than the table and
    the life below the knee is up to 0.1536 % longer (unsafe side, #5433).

    The knee stress SD stays where the first segment reaches the tabulated
    ND. Where log a2' exceeds the table, ND is lowered to the second segment's
    value at SD, 10^(log a2 - k_2 log10(SD)). Below the knee the curve then
    equals the tabulated second segment; above it the life is shorter than the
    tabulated first segment by the same factor, at most 0.1534 %. Where the
    table's log a2 is the higher one (F1, W3), ND is kept: the curve is
    already below the tabulated second segment.
    """
    nd_second = deterministic_power(10.0, log_a2 - k_2 * deterministic_log10(sd))
    if nd_second < nd * (1.0 - _KNEE_TOLERANCE):
        return nd_second
    return nd


def _build_curve_dict() -> dict:
    """Build the full DNV_CURVES dictionary with computed SD values."""
    curves = {}
    for name, params in _RAW_CURVES.items():
        sd = _compute_sd(params["log_a1"], params["k_1"], _ND)
        curves[name] = {
            "k_1": params["k_1"],
            "k_2": params["k_2"],
            "log_a1": params["log_a1"],
            "log_a2": params["log_a2"],
            "ND": _ND,
            "SD": round(sd, 2),
        }
    return curves


DNV_CURVES = _build_curve_dict()


def get_sn_curve(name: str, environment: str = "air") -> WoehlerCurve:
    """
    Return a pyLife WoehlerCurve for a DNV-RP-C203 detail category.

    Parameters
    ----------
    name : str
        Curve name, e.g. 'F', 'D', 'B1'. Case-sensitive.
    environment : str
        One of 'air', 'seawater_cp', 'free_corrosion'.

    Returns
    -------
    WoehlerCurve
        pyLife WoehlerCurve instance ready for .cycles() calls.
    """
    if not isinstance(name, str):
        raise ValueError(f"Unknown curve '{name}'. Available: {sorted(_RAW_CURVES)}")
    name = name.upper()
    if name not in _RAW_CURVES:
        raise ValueError(
            f"Unknown curve '{name}'. Available: {sorted(_RAW_CURVES.keys())}"
        )

    base = _RAW_CURVES[name]

    if environment == "air":
        k_1 = base["k_1"]
        log_a1 = base["log_a1"]
        k_2 = base["k_2"]
        nd = _ND
    elif environment == "seawater_cp":
        k_1 = base["k_1"]
        log_a1 = _SEAWATER_CP_ADJUSTMENTS[name]["log_a1"]
        k_2 = base["k_2"]
        nd = _ND_SEAWATER_CP
    elif environment == "free_corrosion":
        # Single slope m = 3 throughout; ND is only pyLife's reference point.
        k_1 = _c203.M_FREE_CORROSION
        log_a1 = _FREE_CORROSION_LOG_A[name]
        k_2 = k_1
        nd = _ND
    else:
        raise ValueError(
            f"Unknown environment '{environment}'. "
            "Use 'air', 'seawater_cp', or 'free_corrosion'."
        )

    sd = _compute_sd(log_a1, k_1, nd)
    if environment != "free_corrosion":
        nd = _knee_cycles_on_safe_side(base["log_a2"], k_2, sd, nd)

    params = pd.Series({
        "k_1": k_1,
        "SD": sd,
        "ND": nd,
        "k_2": k_2,
    })
    return WoehlerCurve(params)
