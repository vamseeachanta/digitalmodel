"""cost_escalation_factor: independent cases. Equal-weight growth of two BLS producer price indices to 2026, factor = F(base) / F(target)."""

TOOL = "cost_escalation_factor"
FUNCTION = (
    "worldenergydata.cost.escalation_mcp.mcp_tool (over "
    "worldenergydata.cost.escalation.CostEscalator.factor(..., public_only=True))"
)
UNITS_AND_DEFAULTS = [
    "amount_usd: tool whole USD, 0 to 1e12; mcp_tool nominal USD of base_year, 0 to 1e12 inclusive - agree",
    "base_year, target_year: tool integer 1998 to 2026; mcp_tool integer within the held coverage of both series, "
    "1998 to 2026 - agree; no defaults in either",
    "index values: tool and function the calendar-year mean of the monthly BLS values (2026: the months published so far) "
    "- agree; checked here against the BLS API monthly values",
    "factor: tool and function F(base, 2026) / F(target, 2026), F = 0.5 machinery growth + 0.5 drilling growth - agree; "
    "CostEscalator.factor(a, b) alone is the endpoint blend, which is not reciprocal",
    "the function also rejects bool and non-int years and amounts; it accepts no numpy integer types (see the numpy case)",
    "amount_money_year is tool-only (the function gives amount_unit 'USD of <target>')",
]
DIRECT_FIELDS = {
    "factor",
    "amount_usd",
    "reference_year",
    "index_path",
    "provisional_years.0",
    "provisional_years.1",
    "index_points.0.value",
    "index_points.1.value",
    "index_points.2.value",
    "index_points.3.value",
    "index_points.4.value",
    "index_points.5.value",
}

# BLS monthly values, January to December (2026: January to November, August to November preliminary),
# from the BLS Public Data API, series PCU333132333132 (PPI by industry: oil and gas field machinery and
# equipment) and PCU213111213111 (PPI by industry: drilling oil and gas wells), retrieved 23 Dec 2026.
# The annual means agree with the FRED annual averages of the same series to the 3 decimals FRED gives.
MACHINERY_MONTHS = {
    1998: [159.6, 159.5, 159.7, 160.2, 160.1, 160.1, 160.1, 160.4, 160.4, 160.7, 160.7, 160.7],
    2010: [246.9, 247.4, 246.2, 246.9, 247.0, 247.3, 246.8, 246.8, 247.2, 247.5, 246.5, 248.1],
    2020: [268.8, 268.9, 268.9, 269.5, 269.5, 269.5, 269.5, 269.5, 269.5, 270.3, 270.3, 270.3],
    2024: [323.511, 321.612, 321.612, 321.612, 322.099, 323.378, 323.378, 323.378, 323.376, 323.849, 325.543, 325.543],
    2025: [325.583, 325.583, 328.839, 328.881, 328.881, 329.003, 329.003, 329.811, 329.811, 329.811, 329.811, 329.811],
    2026: [332.084, 332.084, 332.084, 333.929, 333.929, 335.005, 335.005, 340.827, 341.990, 341.990, 341.990],
}
DRILLING_MONTHS = {
    1998: [157.3, 158.6, 159.3, 158.9, 158.1, 160.4, 156.5, 154.1, 149.5, 149.1, 147.1, 146.3],
    2010: [312.5, 317.0, 317.4, 317.6, 317.9, 319.8, 329.1, 328.3, 335.0, 335.8, 338.3, 342.5],
    2020: [329.5, 326.2, 321.9, 316.1, 310.5, 310.3, 308.4, 308.8, 307.5, 309.9, 309.4, 308.9],
    2024: [404.067, 404.521, 399.065, 404.480, 404.480, 404.588, 403.698, 403.001, 403.001, 403.001, 402.779, 402.689],
    2025: [402.689, 402.730, 402.730, 402.730, 402.730, 403.570, 397.863, 397.275, 396.668, 396.668, 396.668, 396.668],
    2026: [396.668, 396.179, 396.192, 396.192, 396.730, 396.978, 397.840, 406.705, 401.272, 407.590, 409.662],
}
M = {y: sum(v) / len(v) for y, v in MACHINERY_MONTHS.items()}
D = {y: sum(v) / len(v) for y, v in DRILLING_MONTHS.items()}
REF = 2026


def growth(year):
    """F(year): equal-weight growth of the two indices from year to 2026."""
    return 0.5 * M[REF] / M[year] + 0.5 * D[REF] / D[year]


def factor(base, target):
    return 1.0 if base == target else growth(base) / growth(target)


def args(amount, base, target):
    return dict(amount_usd=amount, base_year=base, target_year=target)


def leg(year):
    return f"(0.5*index_ppi_machinery[{year}:{REF}]+0.5*index_ppi_drilling[{year}:{REF}])"


def expect(amount, base, target, points=False):
    out = {
        "factor": factor(base, target),
        "amount_usd": amount * factor(base, target),
        "amount_money_year": target,
        "reference_year": REF,
        "index_path": "identity (base_year == target_year)" if base == target else f"{leg(base)} / {leg(target)}",
        "provisional_years.0": 2026,
        "provisional_years.1": "absent",
    }
    if points:  # drilling then machinery, years ascending
        years = sorted({base, target, REF})
        values = [D[y] for y in years] + [M[y] for y in years]
        out.update({f"index_points.{i}.value": v for i, v in enumerate(values)})
    return out


UNITS = {
    "factor": "-",
    "amount_usd": "USD of target_year",
    "amount_money_year": "year",
    "reference_year": "year",
    "index_path": "-",
    "provisional_years.0": "year",
    "provisional_years.1": "-",
    **{f"index_points.{i}.value": "index (BLS base = 100)" for i in range(6)},
}
TOL = {"rel": 2e-6}
METHOD = (
    "closed form: F(y) = 0.5 PPI_machinery(2026)/PPI_machinery(y) + 0.5 PPI_drilling(2026)/PPI_drilling(y), factor = "
    "F(base)/F(target), from BLS series PCU333132333132 and PCU213111213111 (BLS Public Data API monthly values, "
    "annual means; same values in FRED annual averages)"
)
NOTE_TOL = "Tolerance 2e-6 relative covers the 4-decimal rounding of the held annual means."

CASES = [
    dict(
        id="typical_tool_example_2010_to_2020",
        kind="typical",
        args=args(1_000_000, 2010, 2020),
        expected=expect(1_000_000, 2010, 2020, points=True),
        tol=TOL,
        units=UNITS,
        source=METHOD,
        status="confirmed",
        note=f"BLS means: machinery 2010 = {sum(MACHINERY_MONTHS[2010]):.3f}/12 = {M[2010]:.4f}, 2020 = {M[2020]:.4f}, "
        f"2026 = {sum(MACHINERY_MONTHS[2026]):.3f}/11 = {M[2026]:.4f}; drilling 2010 = {sum(DRILLING_MONTHS[2010]):.3f}/12 = "
        f"{D[2010]:.4f}, 2020 = {D[2020]:.4f}, 2026 = {sum(DRILLING_MONTHS[2026]):.3f}/11 = {D[2026]:.4f}. "
        f"F(2010) = 0.5 x {M[2026] / M[2010]:.6f} + 0.5 x {D[2026] / D[2010]:.6f} = {growth(2010):.6f}; "
        f"F(2020) = 0.5 x {M[2026] / M[2020]:.6f} + 0.5 x {D[2026] / D[2020]:.6f} = {growth(2020):.6f}; "
        f"factor = {factor(2010, 2020):.6f}, 1,000,000 USD 2010 = {1e6 * factor(2010, 2020):,.0f} USD 2020. "
        "Index points checked against the BLS means. " + NOTE_TOL,
    ),
    dict(
        id="typical_2020_to_reference_year",
        kind="typical",
        args=args(2_500_000, 2020, 2026),
        expected=expect(2_500_000, 2020, 2026),
        tol=TOL,
        units=UNITS,
        source=METHOD,
        status="confirmed",
        note=f"Target = reference year 2026, so the factor is F(2020) itself = {growth(2020):.6f} (F(2026) = 1): "
        f"2,500,000 x {growth(2020):.6f} = {2.5e6 * growth(2020):,.0f} USD 2026. " + NOTE_TOL,
    ),
    dict(
        id="limit_base_equals_target",
        kind="limit",
        args=args(123_456.78, 2015, 2015),
        expected={
            "factor": 1.0,
            "amount_usd": 123_456.78,
            "index_path": "identity (base_year == target_year)",
            "amount_money_year": 2015,
        },
        tol={"rel": 1e-15},
        units=UNITS,
        source="closed form: a cost restated into its own money year is unchanged (factor exactly 1)",
        status="confirmed",
        note="base = target: factor 1 exactly, no index ratio is formed; amount unchanged.",
    ),
    dict(
        id="limit_first_year_and_largest_amount",
        kind="limit",
        args=args(1e12, 1998, 2026),
        expected=expect(1e12, 1998, 2026, points=True),
        tol=TOL,
        units=UNITS,
        source=METHOD + "; tool limits 1998 (first held year) and 1e12 USD",
        status="confirmed",
        note=f"BLS 1998 means: machinery {M[1998]:.4f}, drilling {D[1998]:.4f}. F(1998) = "
        f"0.5 x {M[2026] / M[1998]:.6f} + 0.5 x {D[2026] / D[1998]:.6f} = {growth(1998):.6f}; 1e12 USD 1998 = {1e12 * growth(1998):.6e} USD 2026. " + NOTE_TOL,
    ),
    dict(
        id="limit_zero_amount_reversed_years",
        kind="limit",
        args=args(0, 2024, 2010),
        expected=dict(expect(0, 2024, 2010), amount_usd=0.0),
        tol=dict(TOL, abs=1e-12),
        units=UNITS,
        source=METHOD,
        status="confirmed",
        note="Amount 0 is inside the limits and restates to 0. Base 2024 after target 2010 (de-escalation): "
        f"F(2024)/F(2010) = {growth(2024):.6f} / {growth(2010):.6f} = {factor(2024, 2010):.6f} < 1. BLS 2024 means: "
        f"machinery {M[2024]:.4f}, drilling {D[2024]:.4f} (BLS annual averages 323.241 and 403.281). " + NOTE_TOL,
    ),
    dict(
        id="nonlinear_reciprocal_not_endpoint_blend",
        kind="nonlinear",
        args=args(1_000_000, 2020, 2010),
        expected=expect(1_000_000, 2020, 2010),
        tol=TOL,
        units=UNITS,
        source=METHOD + "; reciprocity of the anchored ratio",
        status="confirmed",
        note=f"Reverse of the tool example: F(2020)/F(2010) = {factor(2020, 2010):.6f} = 1/{factor(2010, 2020):.6f}. "
        f"A blend of ratios is not linear in the indices: the direct endpoint blend 0.5 x {M[2010]:.4f}/{M[2020]:.4f} + "
        f"0.5 x {D[2010]:.4f}/{D[2020]:.4f} = {0.5 * M[2010] / M[2020] + 0.5 * D[2010] / D[2020]:.6f} differs by 0.3 %, and its "
        "product with the forward blend is not 1. The tool anchors both years on 2026 so the two directions are reciprocal. "
        + NOTE_TOL,
    ),
    dict(
        id="unusual_provisional_2026_year",
        kind="unusual",
        args=args(10_000, 2025, 2026),
        expected=expect(10_000, 2025, 2026),
        tol=TOL,
        units=UNITS,
        source=METHOD + "; BLS marks August to November 2026 as preliminary (footnote P)",
        status="confirmed",
        note=f"2026 has 11 months, four of them preliminary: the 2026 means ({M[2026]:.4f}, {D[2026]:.4f}) are part-year "
        "and the tool must list 2026 as provisional. BLS 2025 annual averages 328.736 and 399.916 (M13); means of the months "
        f"{M[2025]:.4f} and {D[2025]:.4f}: F(2025) = 0.5 x {M[2026] / M[2025]:.6f} + 0.5 x {D[2026] / D[2025]:.6f} = "
        f"{growth(2025):.6f}. " + NOTE_TOL,
    ),
    dict(
        id="unusual_year_before_coverage_refused",
        direct_expected={"raises": "McpInputError", "match": "base_year: 1997 is outside the held BLS PPI coverage"},
        kind="unusual",
        args=args(1_000, 1997, 2010),
        expected={"refused": True},
        refusal_match="base_year: must be at least 1998",
        units={},
        source="tool schema: base_year minimum 1998 (first year both indices are held); never extrapolated",
        status="confirmed",
        note="1997 is outside the held coverage: the tool and the function must refuse, not extrapolate.",
    ),
    dict(
        id="unusual_amount_above_limit_refused",
        direct_expected={"raises": "McpInputError", "match": "amount_usd: must be finite and within 0 to 1e12 USD"},
        kind="unusual",
        args=args(1.5e12, 2010, 2020),
        expected={"refused": True},
        refusal_match="amount_usd: must be at most 1000000000000 USD",
        units={},
        source="tool schema: amount_usd maximum 1e12",
        status="confirmed",
        note="1.5e12 USD is above the limit: refused by both channels.",
    ),
    dict(
        id="unusual_fractional_year_refused",
        direct_expected={"raises": "McpInputError", "match": "base_year: must be an integer calendar year"},
        kind="unusual",
        args=args(1_000, 2010.5, 2020),
        expected={"refused": True},
        refusal_match="base_year: must be a whole number",
        units={},
        source="tool schema: base_year is an integer money year",
        status="confirmed",
        note="2010.5 is not a money year: refused by both channels.",
    ),
    dict(
        id="unusual_nan_amount_direct",
        kind="unusual",
        channels=("direct",),
        args=args(1_000, 2010, 2020),
        direct_args=args(float("nan"), 2010, 2020),
        expected={"raises": "McpInputError", "match": "amount_usd: must be finite"},
        units={},
        source="closed form: a NaN amount has no restated value; mcp_tool refuses non-finite amounts",
        status="confirmed",
        note="NaN must raise. The function raises McpInputError, a ValueError subclass.",
    ),
    dict(
        id="unusual_numpy_integer_inputs_direct",
        kind="unusual",
        channels=("direct",),
        args=args(1_000_000, 2010, 2020),
        direct_args=lambda: {k: __import__("numpy").int64(v) for k, v in args(1_000_000, 2010, 2020).items()},
        expected={"factor": factor(2010, 2020), "amount_usd": 1e6 * factor(2010, 2020)},
        tol=TOL,
        units=UNITS,
        source=METHOD,
        status="confirmed",
        note="Same as the tool example with every input a numpy.int64; the result must not change. Finding: mcp_tool "
        "refuses it ('amount_usd: must be a number in USD'), because _check_payload tests isinstance(x, (int, float)) "
        "for the amount and isinstance(x, int) for the years, which numpy.int64 fails.",
        gap_error="McpInputError: amount_usd: must be a number in USD",
        known_gap={"direct": "worldenergydata#2654"},
    ),
]


def direct(a):
    from worldenergydata.cost.escalation_mcp import mcp_tool

    return mcp_tool(dict(a))
