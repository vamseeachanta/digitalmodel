"""Wave alpha factor for weather-restricted marine operations (issue #2769).

Values and clause numbers only, from DNV-OS-H101 "Marine Operations, General",
October 2011, Sec.4 B700, Tables 4-1 to 4-3 (public PDF, EVIDENCE below).
DNV-ST-N001 has since replaced that standard; its tables were not checked
here, so any match with the current edition is assumed, not verified.

The forecast criterion is OP_WF = alpha * OP_LIM (B701). B702 makes the
planned operation period T_POP the minimum time for selecting alpha.
"""

import numpy as np

from digitalmodel.common import validate as _v

EVIDENCE = {
    "standard_designation": "DNV-OS-H101",
    "standard_edition": "October 2011",
    "alpha_clause": "Sec.4 B702, B705, B707, B708",
    "evidence_reference": "https://rules.dnv.com/docs/pdf/dnvpm/codes/docs/2011-10/Os-H101.pdf",
    "current_edition_status": "DNV-ST-N001 not checked; assumed",
}

# Design Hs columns (m) and T_POP row bounds (h), shared by Tables 4-1 to 4-3.
_HS_M = (1.0, 2.0, 4.0, 6.0)
_TPOP_H = (12.0, 24.0, 36.0, 48.0, 72.0)
_TABLES = {
    # B705: one forecast (Level C) or the mean of two or more forecasts.
    "C": ("Table 4-1", ((0.65, 0.76, 0.79, 0.80), (0.63, 0.73, 0.76, 0.78),
                        (0.62, 0.71, 0.73, 0.76), (0.60, 0.68, 0.71, 0.74),
                        (0.55, 0.63, 0.68, 0.72))),
    # B707: Level B services, highest forecast of at least two sources.
    "B": ("Table 4-2", ((0.68, 0.80, 0.83, 0.84), (0.66, 0.77, 0.80, 0.82),
                        (0.65, 0.75, 0.77, 0.80), (0.63, 0.71, 0.75, 0.78),
                        (0.58, 0.66, 0.71, 0.76))),
    # B708: Level A services with a meteorologist at site.
    "A": ("Table 4-3", ((0.72, 0.84, 0.87, 0.88), (0.69, 0.80, 0.84, 0.86),
                        (0.68, 0.78, 0.80, 0.84), (0.66, 0.75, 0.78, 0.81),
                        (0.61, 0.69, 0.75, 0.79))),
}


def wave_alpha_factor(planned_operation_period_h, design_hs_m, forecast_level="C"):
    """Return the tabulated wave alpha factor with its citation record.

    Accepted domain: ``planned_operation_period_h`` (T_POP) a real number in
    (0, 72] h; a selection period above 72 h is outside these tables. A longer
    operation can still be weather restricted (B506) if weather is watched
    continuously and it can be halted safely; B703 then selects alpha with
    T_POP = forecast interval + time to a safe condition (12 + 6 = 18 h).
    ``design_hs_m`` a real number of at least 1 m; Note 3 to Table 4-1 gives
    no tabulated value below 1 m. ``forecast_level`` is "C" (Table 4-1),
    "B" (Table 4-2: the highest of two or more recognised forecasts) or "A"
    (Table 4-3: a meteorologist at site); the caller asserts that condition.
    Table 4-1 holds the lowest values, so "C" is never less conservative.
    Booleans, NaN, infinities, None, text, complex and time values are refused.

    T_POP selects the first row whose bound is at least T_POP (no interpolation
    between rows). Hs interpolates linearly between the 1, 2, 4 and 6 m columns,
    and Hs above 6 m takes the 6 m column. The monitoring Tables 4-4 and 4-5
    are not implemented.
    """
    period = _v.positive("planned_operation_period_h", planned_operation_period_h)
    # A higher-precision input can round down onto a row bound. Keep the
    # recorded float on the same side of that bound as the supplied period.
    if period in _TPOP_H and planned_operation_period_h > int(period):
        period = float(np.nextafter(period, np.inf))
    if period > _TPOP_H[-1]:
        raise ValueError(f"planned_operation_period_h exceeds 72 h, got {planned_operation_period_h!r}")
    hs = _v.finite("design_hs_m", design_hs_m)
    if design_hs_m < int(_HS_M[0]):
        raise ValueError(f"design_hs_m must be at least 1 m (Table 4-1 Note 3), got {design_hs_m!r}")
    if not isinstance(forecast_level, str):
        raise TypeError(f"forecast_level must be 'A', 'B' or 'C', got {forecast_level!r}")
    if forecast_level not in _TABLES:
        raise ValueError(f"forecast_level must be 'A', 'B' or 'C', got {forecast_level!r}")
    table, rows = _TABLES[forecast_level]
    row = rows[next(i for i, bound in enumerate(_TPOP_H) if period <= bound)]
    return {
        "value": float(np.interp(hs, _HS_M, row)),
        "alpha_table": table,
        "dependencies": {"planned_operation_period_h": period, "design_hs_m": hs,
                         "forecast_level": str(forecast_level)},
        **EVIDENCE,
    }
