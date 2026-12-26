"""cost_scope_crosscheck: independent cases. Published rows restated to USD 2026 with the equal-weight BLS PPI growth, span and inclusive deciles, quote per unit."""

import statistics

TOOL = "cost_scope_crosscheck"
FUNCTION = (
    "worldenergydata.cost.scope_crosscheck_mcp.mcp_tool (over "
    "worldenergydata.cost.scope_crosscheck.cross_check)"
)
UNITS_AND_DEFAULTS = [
    "quantities: tool and function wells, trees, manifolds, risers [count]; surf_km, umbilical_km, tieback_km [km]; "
    "host_tonnes [t] - agree; no defaults",
    "quotes: tool and function element and project quotes in millions of the quote currency (USD MM), opex_per_boe "
    "in currency per boe - agree; only USD is compared in both",
    "money_year: tool and function 1998 to 2026, restated to USD 2026 with the equal-weight BLS PPI growth, factor "
    "rounded to 6 decimals, restated figures to 4 decimals - agree",
    "development_type: tool enum of 7 register labels; mcp_tool accepts any nonempty string and returns 'no register rows' "
    "for an unknown one - the tool is narrower",
    "quote value: tool exclusiveMinimum 0 (a zero quote is refused); mcp_tool minimum 0 (a zero quote is compared) - differ",
    "name and invented: accepted by mcp_tool, not by the tool schema (additionalProperties false) - the tool is narrower",
    "quote escalation: tool quote.escalation_factor; function quote.escalation.factor - the adapter maps it",
    "OPEX: the tool always returns no reference range (no valued OPEX row is held); the function computes it from "
    "field_opex_observations.csv, which holds only rows to do - same result today",
]

# BLS producer price indices, calendar-year means. 1998 and 2010-2025: FRED annual averages (fredgraph.csv, fq=Annual,
# fam=avg, 3 decimals) of PCU333132333132 (oil and gas field machinery) and PCU213111213111 (drilling oil and gas
# wells); 2026: mean of the 11 monthly values January-November 2026 from the BLS Public Data API (same in FRED).
MACHINERY = {
    1998: 160.183, 2010: 247.050, 2011: 253.392, 2012: 260.750, 2013: 263.767, 2014: 267.800, 2015: 267.917,
    2016: 266.075, 2017: 265.425, 2018: 268.025, 2019: 271.408, 2020: 269.542, 2021: 273.772, 2022: 291.981,
    2023: 310.004, 2024: 323.241, 2025: 328.736,
    2026: sum([332.084, 332.084, 332.084, 333.929, 333.929, 335.005, 335.005, 340.827, 341.990, 341.990, 341.990]) / 11,
}
DRILLING = {
    1998: 154.600, 2010: 325.933, 2011: 362.750, 2012: 391.608, 2013: 433.717, 2014: 452.025, 2015: 374.217,
    2016: 314.358, 2017: 323.567, 2018: 332.317, 2019: 336.967, 2020: 313.950, 2021: 319.712, 2022: 377.979,
    2023: 402.822, 2024: 403.281, 2025: 399.916,
    2026: sum([396.668, 396.179, 396.192, 396.192, 396.730, 396.978, 397.840, 406.705, 401.272, 407.590, 409.662]) / 11,
}


def F(year):
    """Growth from year to 2026: 0.5 machinery ratio + 0.5 drilling ratio."""
    return 0.5 * MACHINERY[2026] / MACHINERY[year] + 0.5 * DRILLING[2026] / DRILLING[year]


# Dataset rows the tool cites (worldenergydata unit_rates.csv and the sanctioned-project register), values only:
# (value kind, value, low, high, money year), USD MM per km, USD MM per tree or USD per tonne.
SURF = [
    ("lower_bound", None, 8.93, None, 2023), ("range", None, 3.95, 7.89, 2023), ("point", 10.00, None, None, 2024),
    ("point", 11.67, None, None, 2014), ("range", None, 4.17, 8.33, 2018), ("range", None, 8.33, 13.89, 2020),
    ("point", 4.40, None, None, 2013), ("lower_bound", None, 2.88, None, 2015), ("lower_bound", None, 5.36, None, 2021),
    ("upper_bound", None, None, 6.77, 2019),
]  # 10 rows, 10 source pages
TREES = [
    ("range", None, 12.20, 24.39, 2020), ("range", None, 9.80, 19.61, 2021), ("range", None, 11.36, 22.73, 2023),
    ("range", None, 10.42, 20.83, 2024), ("point", 19.17, None, None, 2010),
]  # 5 rows, 5 source pages
HOST = [("point", 20968, None, None, 2013), ("point", 47945, None, None, 2013), ("point", 50000, None, None, 2012)]
# 3 rows from 2 source pages (the first two share one page)
TIEBACK_CAPEX = [  # (gross CAPEX USD MM, wells, money year), 13 usable subsea_tieback register rows
    (1000, 3, 2023), (713, 2, 2025), (697, 2, 2017), (1980, 6, 2025), (4200, 4, 2026), (235, 3, 2021), (1200, 2, 2024),
    (230, 2, 2021), (700, 3, 2022), (260, 1, 2025), (850, 5, 2022), (850, 5, 2022), (275, 4, 2018),
]
TIEBACK_WELLS = [1] * 8 + [2] * 15 + [3] * 17 + [4] * 8 + [5] * 5 + [6] * 3 + [7] * 2 + [8] * 4 + [10] * 2 + [
    11, 12, 12, 14, 16, 24]  # 70 subsea_tieback register rows with WELL_COUNT
FPSO_WELLS = [2, 10, 14, 15, 23]  # 5 new_host_fpso rows
TIEBACK_MANIFOLDS = [1, 2, 2, 3]  # 4 subsea_tieback rows
SEMI_WELLS = [10, 11]  # 2 new_host_semi rows


def restated(rows):
    """Each row as an interval in USD 2026: a point is [v, v], a bound is open on one side."""
    out = []
    for kind, value, low, high, year in rows:
        f = F(year)
        if value is not None:
            out.append((value * f, value * f))
        else:
            out.append((None if low is None else low * f, None if high is None else high * f))
    return out


def deciles(points):
    """P10, P50, P90 by inclusive linear interpolation (Python statistics.quantiles, method='inclusive')."""
    if len(points) < 5:
        return None, None, None
    cuts = statistics.quantiles(sorted(points), n=10, method="inclusive")
    return cuts[0], cuts[4], cuts[8]


def span(intervals, points):
    lows = [lo for lo, _ in intervals if lo is not None]
    highs = [hi for _, hi in intervals if hi is not None]
    p10, p50, p90 = deciles(points)
    return dict(low=min(lows), high=max(highs), p10=p10, p50=p50, p90=p90, point_rows=len(points),
                open_ended_rows=sum(lo is None or hi is None for lo, hi in intervals))


def positions(value, intervals):
    rows = {"below": 0, "within": 0, "above": 0}
    for lo, hi in intervals:
        rows["below" if lo is not None and value < lo else "above" if hi is not None and value > hi else "within"] += 1
    return rows


def where(value, s):
    side = "below span" if value < s["low"] else "above span" if value > s["high"] else "within span"
    if s["p10"] is None:
        return side, None
    pct = ("below p10" if value < s["p10"] else "p10-p50" if value < s["p50"]
           else "p50-p90" if value <= s["p90"] else "above p90")
    return side, pct


def element(prefix, s, quantity=None, divisor=1.0):
    out = {f"{prefix}.status": "range"}
    out.update({f"{prefix}.range.{k}": v for k, v in s.items()})
    if quantity:
        out.update({f"{prefix}.scaled_range.{k}": (None if s[k] is None else s[k] * quantity / divisor)
                    for k in ("low", "high", "p10", "p50", "p90")})
    return out


def scaled_tol(prefix, quantity, divisor=1.0):
    """The tool scales its 4-decimal span, so the rounding grows with the quantity."""
    return {f"{prefix}.scaled_range.{k}": {"rel": 1e-5, "abs": 6e-5 * quantity / divisor}
            for k in ("low", "high", "p10", "p50", "p90")}


def quote_at(prefix, per_unit, s, intervals):
    side, pct = where(per_unit, s)
    out = {f"{prefix}.quote.position.unit_value": per_unit, f"{prefix}.quote.position.span_position": side}
    out.update({f"{prefix}.quote.position.row_positions.{k}": v for k, v in positions(per_unit, intervals).items()})
    if pct:
        out[f"{prefix}.quote.position.percentile_position"] = pct
    return out


def check_at(prefix, value, points):
    intervals = [(v, v) for v in points]
    s = span(intervals, points)
    side, pct = where(value, s)
    out = {f"{prefix}.status": "range", f"{prefix}.position.span_position": side}
    out.update({f"{prefix}.range.{k}": s[k] for k in ("low", "high", "p10", "p50", "p90", "point_rows")})
    out.update({f"{prefix}.position.row_positions.{k}": v for k, v in positions(value, intervals).items()})
    if pct:
        out[f"{prefix}.position.percentile_position"] = pct
    return out


NO_TYPE = "development_type not given; register rows are matched on it"
NEEDED = "2 independent sources needed"
TOL = {"rel": 1e-5, "abs": 6e-5}
METHOD = (
    "closed form on the cited dataset rows: each row restated to USD 2026 with F(y) = 0.5 PPI_machinery(2026)/PPI_machinery(y) "
    "+ 0.5 PPI_drilling(2026)/PPI_drilling(y) (BLS PCU333132333132 and PCU213111213111, FRED annual averages; 2026 from "
    "the BLS API months), span = lowest to highest value or bound, P10/P50/P90 by inclusive linear interpolation for 5 or "
    "more point values; quote per unit = quote x F(money year) / quantity x divisor"
)
# The index values are confirmed in BLS and FRED; the cited row values are taken from the dataset and were not
# rechecked against each source page, so a case that rests on them is marked assumed.
ROWS_STATUS = "assumed"
NOTE_TOL = ("Tolerance 1e-5 relative plus 6e-5 absolute covers the 3-decimal FRED means and the tool's 6- and "
            "4-decimal rounding.")

# --- case A: SURF quote in 2026 money
SURF_I = restated(SURF)
SURF_P = [lo for (kind, *_), (lo, _hi) in zip(SURF, SURF_I) if kind == "point"]
SURF_S = span(SURF_I, SURF_P)
A = dict(quantities={"surf_km": 30}, quotes={"surf_km": {"value": 250, "currency": "USD", "money_year": 2026}})
# --- case B: trees quote in 2025 money
TREES_I = restated(TREES)
TREES_P = [lo for (kind, *_), (lo, _hi) in zip(TREES, TREES_I) if kind == "point"]
TREES_S = span(TREES_I, TREES_P)
B = dict(quantities={"trees": 4}, quotes={"trees": {"value": 80, "currency": "USD", "money_year": 2025}})
# --- case C: project CAPEX per well
CAPEX_V = [c * F(y) / w for c, w, y in TIEBACK_CAPEX]
CAPEX_I = [(v, v) for v in CAPEX_V]
CAPEX_S = span(CAPEX_I, CAPEX_V)
C = dict(development_type="subsea_tieback", quantities={"wells": 4},
         quotes={"project_capex": {"value": 900, "currency": "USD", "money_year": 2026}})
# --- case D: SURF quote exactly at the span high (4 decimals)
D_HIGH = round(13.89 * F(2020), 4)
D = dict(quantities={"surf_km": 10}, quotes={"surf_km": {"value": round(D_HIGH * 10, 3), "currency": "USD", "money_year": 2026}})
# --- case H: host weight, USD per tonne
HOST_I = restated(HOST)
HOST_S = span(HOST_I, [lo for lo, _ in HOST_I])
H = dict(quantities={"host_tonnes": 30000}, quotes={"host_tonnes": {"value": 1000, "currency": "USD", "money_year": 2013}})
# --- case Q: tree quote in 1998 money
Q = dict(quantities={"trees": 2}, quotes={"trees": {"value": 50, "currency": "USD", "money_year": 1998}})
FPSO = dict(development_type="new_host_fpso", quantities={"wells": 15})
SEMI = dict(development_type="new_host_semi", quantities={"wells": 11, "trees": 11, "risers": 2})

CASES = [
    dict(
        id="typical_surf_quote_2026_money",
        kind="typical",
        args=A,
        expected={
            "elements.0.element": "surf_km",
            **element("elements.0", SURF_S, 30),
            "elements.0.range.n_rows": 10,
            "elements.0.range.n_sources": 10,
            "elements.0.quote.escalation_factor": 1.0,
            "elements.0.quote.value_usd_mm_2026": 250.0,
            **quote_at("elements.0", 250 / 30, SURF_S, SURF_I),
            "quantity_checks.0.status": "no reference range",
            "quantity_checks.0.reason": NO_TYPE,
        },
        tol=TOL,
        field_tol=scaled_tol("elements.0", 30),
        units={"elements.0.range.*": "USD MM 2026 per km", "elements.0.scaled_range.*": "USD MM 2026",
               "elements.0.quote.position.unit_value": "USD MM 2026 per km", "row counts": "count"},
        source=METHOD + "; 10 SURF EPCI rows of unit_rates.csv (installation, mm_per_km, epci_line)",
        status=ROWS_STATUS,
        note=f"Lowest bound 2.88 (2015) x F(2015) {F(2015):.6f} = {SURF_S['low']:.4f}; highest 13.89 (2020) x F(2020) "
        f"{F(2020):.6f} = {SURF_S['high']:.4f} USD MM/km; 3 points, so no percentiles; 4 one-sided rows. x 30 km: "
        f"{SURF_S['low'] * 30:.3f} to {SURF_S['high'] * 30:.3f} USD MM. Quote 250 / 30 = 8.3333 per km, within the span; "
        "against each row: below 4 (9.28+, 10.17, 12.50, 10.51-17.52), within 3, above 3 (4.11-8.20, 4.84, <=8.22). "
        "No development_type, so the register length check has no range. "
        "The captured 2.88 row (corrected upstream in worldenergydata #2676) says the condensate line length "
        "is not stated, but its cited article gives 52 km of gas export line and a 3.6 km condensate pipe-in-pipe. "
        "150 / 52 = 2.884615 (2.88 x F(2015) 1.162587 = 3.3483 in 2026 money); counting both, 150 / 55.6 = 2.697842. "
        "The capture is kept as received; the expected value follows the register as held. " + NOTE_TOL,
    ),
    dict(
        id="typical_tree_quote_2025_money",
        kind="typical",
        args=B,
        expected={
            **element("elements.0", TREES_S, 4),
            "elements.0.quote.escalation_factor": F(2025),
            "elements.0.quote.value_usd_mm_2026": 80 * F(2025),
            **quote_at("elements.0", 80 * F(2025) / 4, TREES_S, TREES_I),
        },
        tol=TOL,
        field_tol=scaled_tol("elements.0", 4),
        units={"elements.0.range.*": "USD MM 2026 per tree", "elements.0.quote.value_usd_mm_2026": "USD MM 2026"},
        source=METHOD + "; 5 subsea-tree rows of unit_rates.csv (subsea_hardware, mm_each, sps_package)",
        status=ROWS_STATUS,
        note=f"Quote 80 USD MM of 2025 x F(2025) {F(2025):.6f} = {80 * F(2025):.4f} USD MM 2026, / 4 = "
        f"{20 * F(2025):.4f} per tree. Span 10.42 x F(2024) = {TREES_S['low']:.4f} to 24.39 x F(2020) = "
        f"{TREES_S['high']:.4f}; one point (19.17 of 2010 = {19.17 * F(2010):.4f}), no percentiles. Rows: below 1 "
        "(the 2010 point), within 4. " + NOTE_TOL,
    ),
    dict(
        id="nonlinear_capex_per_well_deciles",
        kind="nonlinear",
        args=C,
        expected={
            "elements.0.element": "project_capex",
            **element("elements.0", CAPEX_S, 4),
            "elements.0.range.n_rows": 13,
            **quote_at("elements.0", 900 / 4, CAPEX_S, CAPEX_I),
            **check_at("quantity_checks.0", 4, TIEBACK_WELLS),
        },
        tol=TOL,
        field_tol=scaled_tol("elements.0", 4),
        units={"elements.0.range.*": "USD MM 2026 per well", "quantity_checks.0.range.*": "wells"},
        source=METHOD + "; 13 subsea_tieback register rows with gross USD CAPEX, money year and well count; "
        "70 subsea_tieback rows with a well count",
        status=ROWS_STATUS,
        note=f"CAPEX x F(money year) / wells for the 13 rows, e.g. 275 (2018) x {F(2018):.6f} / 4 = {CAPEX_S['low']:.4f} "
        f"(lowest) and 4200 (2026) / 4 = 1050 (highest). 13 points, inclusive deciles: P10 at position 1.2 = "
        f"{CAPEX_S['p10']:.4f}, P50 = 7th value {CAPEX_S['p50']:.4f} (260 x F(2025)), P90 at position 10.8 = "
        f"{CAPEX_S['p90']:.4f}. Quote 900 / 4 = 225: within span, P10-P50, below 8 rows, above 5. Wells 4 against 70 "
        "register counts: P10 1, P50 3, P90 10, P50-P90; 22 rows above 4, 8 equal, 40 below. " + NOTE_TOL,
    ),
    dict(
        id="limit_quote_at_span_high",
        kind="limit",
        args=D,
        expected={
            "elements.0.range.high": 13.89 * F(2020),
            "elements.0.quote.position.unit_value": D_HIGH,
            "elements.0.quote.position.span_position": "within span",
            "elements.0.quote.position.row_positions.above": 6,
            "elements.0.quote.position.row_positions.within": 4,
            "elements.0.quote.position.row_positions.below": 0,
        },
        tol=TOL,
        units={"elements.0.range.high": "USD MM 2026 per km"},
        source=METHOD + "; the span is inclusive (lowest to highest published value or bound)",
        status=ROWS_STATUS,
        note=f"The highest SURF figure is 13.89 x F(2020) = {13.89 * F(2020):.5f}, {D_HIGH} to 4 decimals. A quote of "
        f"{D['quotes']['surf_km']['value']} USD MM 2026 for 10 km is {D_HIGH} per km, equal to the high: within span. "
        "Against the rows: within the 8.33-13.89 range row (at its top) and the three lower bounds (4); above the other "
        "two ranges, the three points and the 6.77 upper bound (6); below none. The tool states each restated figure "
        "to 4 decimals, so the equality is with the stated high.",
    ),
    dict(
        id="nonlinear_exactly_five_points_percentiles",
        kind="nonlinear",
        args=FPSO,
        expected={
            **check_at("quantity_checks.0", 15, FPSO_WELLS),
            "elements.0.element": "project_capex",
            "elements.0.status": "no reference range",
            "elements.0.reason": "0 register project(s) with gross USD CAPEX, money year and well count; 2 needed",
        },
        tol={"rel": 1e-12, "abs": 1e-12},
        units={"quantity_checks.0.range.*": "wells"},
        source=METHOD + "; 5 new_host_fpso register rows with a well count (the percentile threshold)",
        status=ROWS_STATUS,
        note="Well counts 2, 10, 14, 15, 23: exactly 5 points, so percentiles are given. Inclusive deciles, position "
        "p(n-1): P10 at 0.4 = 2 + 0.4 x 8 = 5.2; P50 at 2.0 = 14; P90 at 3.6 = 15 + 0.6 x 8 = 19.8. Wells 15 > P50 and "
        "<= P90: P50-P90; rows below 1 (23), within 1, above 3. No new_host_fpso row has usable gross CAPEX: no range.",
    ),
    dict(
        id="limit_four_points_no_percentiles",
        kind="limit",
        args=dict(development_type="subsea_tieback", quantities={"manifolds": 2}),
        expected={
            **check_at("quantity_checks.0", 2, TIEBACK_MANIFOLDS),
            "elements.0.element": "manifolds",
            "elements.0.status": "no reference range",
            "elements.0.reason": "0 valued row(s) from 0 source(s); " + NEEDED,
        },
        tol={"rel": 1e-12, "abs": 1e-12},
        units={"quantity_checks.0.range.*": "manifolds"},
        source=METHOD + "; 4 subsea_tieback register rows with a manifold count; no valued manifold unit-rate row",
        status=ROWS_STATUS,
        note="Manifold counts 1, 2, 2, 3: 4 points, one short of 5, so P10, P50 and P90 are null; span 1 to 3, value 2 "
        "within; rows below 1 (3), within 2, above 1. The only manifold unit-rate row is still to do: no range.",
    ),
    dict(
        id="limit_two_sources_minimum",
        kind="limit",
        args=H,
        expected={
            **element("elements.0", HOST_S, 30000, 1e6),
            "elements.0.range.n_rows": 3,
            "elements.0.range.n_sources": 2,
            "elements.0.quote.escalation_factor": F(2013),
            **quote_at("elements.0", 1000 * F(2013) / 30000 * 1e6, HOST_S, HOST_I),
        },
        tol=TOL,
        field_tol=scaled_tol("elements.0", 30000, 1e6),
        units={"elements.0.range.*": "USD 2026 per tonne", "elements.0.scaled_range.*": "USD MM 2026"},
        source=METHOD + "; 3 floater fabrication rows of unit_rates.csv from 2 source pages (the minimum)",
        status=ROWS_STATUS,
        note=f"Three point rows from two source pages, the minimum for a range. 20968 and 47945 USD/t of 2013 x "
        f"{F(2013):.6f}, 50000 of 2012 x {F(2012):.6f}: span {HOST_S['low']:.1f} to {HOST_S['high']:.1f} USD/t; 3 points, "
        f"no percentiles. Divisor 1e6: x 30000 t / 1e6 = {HOST_S['low'] * 0.03:.4f} to {HOST_S['high'] * 0.03:.4f} USD MM. "
        f"Quote 1000 USD MM of 2013 = {1000 * F(2013):.3f} USD MM 2026, / 30000 t x 1e6 = "
        f"{1000 * F(2013) / 0.03:.1f} USD/t, within.",
    ),
    dict(
        id="limit_one_register_row_and_one_source",
        kind="limit",
        args=SEMI,
        expected={
            **check_at("quantity_checks.0", 11, SEMI_WELLS),
            "quantity_checks.1.status": "no reference range",
            "quantity_checks.1.reason": "1 register project(s) state subsea_trees; 2 needed",
            "quantity_checks.2.status": "no reference range",
            "quantity_checks.2.reason": "0 register project(s) state riser_count; 2 needed",
            "elements.1.element": "risers",
            "elements.1.status": "no reference range",
            "elements.1.reason": "1 valued row(s) from 1 source(s); " + NEEDED,
        },
        tol={"rel": 1e-12, "abs": 1e-12},
        units={"quantity_checks.0.range.*": "wells"},
        source=METHOD + "; 2 new_host_semi rows with a well count, 1 with a tree count; 1 riser unit-rate row",
        status=ROWS_STATUS,
        note="Two semi rows state wells (10, 11): a range, no percentiles; 11 equals the high, within span; rows above 1 "
        "(10), within 1. One row states trees and none risers: no range. One riser unit-rate row from one source: no range.",
    ),
    dict(
        id="unusual_tree_quote_1998_money_far_above",
        kind="unusual",
        args=Q,
        expected={
            "elements.0.quote.escalation_factor": F(1998),
            "elements.0.quote.value_usd_mm_2026": 50 * F(1998),
            **quote_at("elements.0", 50 * F(1998) / 2, TREES_S, TREES_I),
        },
        tol=TOL,
        units={"elements.0.quote.value_usd_mm_2026": "USD MM 2026"},
        source=METHOD + "; first held money year 1998",
        status=ROWS_STATUS,
        note=f"F(1998) = {F(1998):.6f}: 50 USD MM of 1998 = {50 * F(1998):.3f} USD MM 2026, {25 * F(1998):.3f} per tree, "
        f"above the highest tree figure {TREES_S['high']:.4f} and above every row (5).",
    ),
    dict(
        id="unusual_non_usd_quote_not_compared",
        kind="unusual",
        args=dict(quantities={"trees": 4}, quotes={"trees": {"value": 80, "currency": "EUR", "money_year": 2025}}),
        expected={
            "elements.0.status": "range",
            "elements.0.quote.not_compared": "quote is not in USD; no exchange rate is applied",
            "elements.0.quote.position": None,
            "elements.0.quote.value_usd_mm_2026": "absent",
            "elements.0.quote.escalation_factor": "absent",
        },
        units={},
        source="tool description: compare USD only; no exchange rate is applied",
        status="confirmed",
        note="An EUR quote is shown but not restated or placed: no position, no USD 2026 value. The tree range still stands.",
    ),
    dict(
        id="unusual_capex_without_development_type",
        kind="unusual",
        args=dict(quantities={"wells": 4}, quotes={"project_capex": {"value": 900, "currency": "USD", "money_year": 2026}}),
        expected={
            "elements.0.status": "no reference range",
            "elements.0.reason": NO_TYPE,
            "elements.0.quote.value_usd_mm_2026": 900.0,
            "elements.0.quote.position": None,
            "quantity_checks.0.reason": NO_TYPE,
        },
        units={"elements.0.quote.value_usd_mm_2026": "USD MM 2026"},
        source="tool schema: development_type 'Required for project ranges'",
        status="confirmed",
        note="Register rows are matched on development_type only; without it no CAPEX or well range is given, and the "
        "quote (900 x 1 = 900 USD MM 2026) is not placed.",
    ),
    dict(
        id="unusual_opex_quote_no_valued_rows",
        kind="unusual",
        args=dict(quotes={"opex_per_boe": {"value": 12.5, "currency": "USD", "money_year": 2024, "cost_scope": "lifting"}}),
        expected={
            "elements.0.element": "opex_per_boe",
            "elements.0.status": "no reference range",
            "elements.0.reason": "0 valued OPEX row(s) from 0 source(s); " + NEEDED,
        },
        units={},
        source="field_opex_observations.csv: every per-boe row is still to do (no value); 2 sources needed for a range",
        status="confirmed",
        note="No valued OPEX row is held, so the OPEX quote has no range and no value is estimated.",
    ),
    dict(
        id="unusual_capex_quote_without_wells_refused",
        direct_expected={"raises": "ScopeInputError", "match": "quotes.project_capex needs a positive quantities.wells"},
        kind="unusual",
        args=dict(development_type="subsea_tieback",
                  quotes={"project_capex": {"value": 900, "currency": "USD", "money_year": 2026}}),
        expected={"refused": True},
        refusal_match="quotes.project_capex needs quantities.wells above 0",
        units={},
        source="tool schema: quotes 'CAPEX needs wells'",
        status="confirmed",
        note="A project CAPEX quote cannot be put per well without a well count: refused by both channels.",
    ),
    dict(
        id="unusual_empty_scope_refused",
        direct_expected={"raises": "ScopeInputError", "match": "quantities: at least one quantity or quote is required"},
        kind="unusual",
        args={},
        expected={"refused": True},
        refusal_match="at least one quantity or quote is required",
        units={},
        source="tool description: at least one quantity or quote is required",
        status="confirmed",
        note="Nothing to compare: refused by both channels.",
    ),
    dict(
        id="unusual_zero_quote_refused",
        channels=("mcp",),
        schema_only="the tool refuses a zero quote; the port computes its position",
        kind="unusual",
        args=dict(quantities={"trees": 4}, quotes={"trees": {"value": 0, "currency": "USD", "money_year": 2025}}),
        expected={"refused": True},
        refusal_match="quotes.trees.value: must be greater than 0",
        units={},
        source="tool schema: quote value exclusiveMinimum 0",
        status="confirmed",
        note="A zero quote is refused by the tool. mcp_tool's schema has minimum 0 and compares it, so the direct channel "
        "has no expectation here (a stated schema difference, see UNITS_AND_DEFAULTS).",
    ),
    dict(
        id="unusual_nan_quantity_direct",
        kind="unusual",
        channels=("direct",),
        args=dict(quantities={"surf_km": 30}),
        direct_args=dict(quantities={"surf_km": float("nan")}),
        expected={"raises": "ScopeInputError", "match": "quantities.surf_km: must be a finite number"},
        units={},
        source="closed form: a NaN length has no per-km value; mcp_tool refuses non-finite numbers",
        status="confirmed",
        note="NaN must raise. The function raises ScopeInputError, a ValueError subclass.",
    ),
    dict(
        id="unusual_numpy_integer_inputs_direct",
        kind="unusual",
        channels=("direct",),
        args=FPSO,
        direct_args=lambda: dict(development_type="new_host_fpso", quantities={"wells": __import__("numpy").int64(15)}),
        expected=check_at("quantity_checks.0", 15, FPSO_WELLS),
        tol={"rel": 1e-12, "abs": 1e-12},
        units={"quantity_checks.0.range.*": "wells"},
        source=METHOD,
        status=ROWS_STATUS,
        note="Same as nonlinear_exactly_five_points_percentiles with the well count a numpy.int64; the result must not "
        "change. Finding: mcp_tool refuses it ('quantities.wells: must be a finite number'), because the schema check "
        "tests isinstance(value, (int, float)), which numpy.int64 fails.",
        gap_error="ScopeInputError: quantities.wells: must be a finite number",
        known_gap={"direct": "worldenergydata#2654"},
    ),
]


def direct(a):
    from worldenergydata.cost.scope_crosscheck_mcp import mcp_tool

    out = mcp_tool(a)
    for e in out.get("elements", []):
        quote = e.get("quote")
        if quote and "escalation" in quote:
            quote["escalation_factor"] = quote["escalation"]["factor"]
    return out
