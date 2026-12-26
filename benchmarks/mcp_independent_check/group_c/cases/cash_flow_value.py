"""cash_flow_value: independent cases. NPV = sum CF_t / (1 + i)^t from t = 0, IRR as the roots of that sum, payback on the cumulative flow."""

import math

TOOL = "cash_flow_value"
FUNCTION = (
    "worldenergydata.fdas.core.financial.calculate_npv and payback_analysis, with "
    "worldenergydata.common.finance.internal_rates_of_return and select_internal_rate"
)
UNITS_AND_DEFAULTS = [
    "cash_flows: tool any currency, first flow at t = 0; function cashflows in their own currency, values[0] at t = 0 "
    "(finance.discounted_cash_flows) - agree",
    "discount_rate_percent: tool percent per year; calculate_npv(discount_rate_annual) takes a fraction - the adapter divides by 100",
    "period: tool required, 'monthly' or 'annual'; calculate_npv and payback_analysis default to 'monthly' - the tool has no "
    "default, so the default never applies; the adapter passes the period",
    "monthly rate: tool and function (1 + r)^(1/12) - 1, the effective monthly rate of an annual effective rate, not the "
    "nominal r/12 - agree",
    "rate limits: tool -99 to 1000 % per year; calculate_npv accepts any finite rate at or above -100 % (PRO-106: no upper limit) "
    "- the tool is narrower",
    "IRR: tool and function give a rate only when it is the only root, or the only root at or above zero; NumPy Financial irr "
    "(the cited reference) instead returns the root closest to zero - stated in the tool method, so not a finding",
    "payback: tool and function report the first whole period at which the cumulative flow, having been below zero, is at "
    "zero or above; the textbook interpolated payback (e.g. 2.6 years for -1000, 300, 400, 500, 200) is not given - stated "
    "in the tool method",
    "payback not reached: the tool returns payback_periods and payback_years null; payback_analysis returns len(cash_flows) "
    "and +inf - same status, different sentinel",
    "the function returns no period rate: discount_rate_per_period and period are tool-only fields",
]
DIRECT_FIELDS = {
    "npv",
    "irr_per_period",
    "irr_annual",
    "payback_status",
    "payback_periods",
    "payback_years",
    "payback_falls_below_zero_again_at",
    "rates_per_period.0",
    "rates_per_period.1",
    "rates_per_period.2",
    "rates_per_period.3",
}


def args(flows, rate, period="annual"):
    return dict(cash_flows=flows, discount_rate_percent=rate, period=period)


def period_rate(rate_percent, period):
    """Effective rate per period: annual, or (1 + r)^(1/12) - 1 for months."""
    r = rate_percent / 100
    return (1 + r) ** (1 / 12) - 1 if period == "monthly" else r


def npv(flows, i):
    # NumPy Financial 1.0.0 npv, Notes: sum_{t=0}^{M-1} values_t / (1 + rate)^t.
    return sum(cf / (1 + i) ** t for t, cf in enumerate(flows))


def root(flows, low, high):
    """The rate in (low, high) at which npv(flows) = 0, by bisection (written here, not the tool's scan)."""
    f_low = npv(flows, low)
    for _ in range(200):
        mid = 0.5 * (low + high)
        f_mid = npv(flows, mid)
        if (f_mid < 0) == (f_low < 0):
            low, f_low = mid, f_mid
        else:
            high = mid
    return 0.5 * (low + high)


UNITS = {
    "npv": "currency",
    "discount_rate_per_period": "fraction per period",
    "irr_per_period": "fraction per period",
    "irr_annual": "fraction per year",
    "rates_per_period.0": "fraction per period",
    "rates_per_period.1": "fraction per period",
    "rates_per_period.2": "fraction per period",
    "rates_per_period.3": "fraction per period",
    "payback_status": "-",
    "payback_periods": "periods",
    "payback_years": "years",
    "payback_falls_below_zero_again_at": "period index",
}
NUMPY = (
    "published: NumPy Financial 1.0.0 (2019) docstring examples, numpy_financial/_financial.py, npv and irr "
    "(raw.githubusercontent.com/numpy/numpy-financial/v1.0.0); first value at t = 0"
)
MS_NPV = "published: Microsoft Support, NPV function, example 2 (initial cost added outside NPV, so at t = 0)"
MS_IRR = "published: Microsoft Support, IRR function, example (results to 0.1 %)"
METHOD = (
    "closed form: NPV = sum CF_t / (1 + i)^t from t = 0 (NumPy Financial 1.0.0 npv Notes; Microsoft NPV with the initial "
    "flow added outside); IRR = every i > -1 with NPV = 0; payback = first period with cumulative flow >= 0 after it was < 0"
)

MS = [-40000, 8000, 9200, 10000, 12000, 14500]
MS_LOSS = MS + [-9000]
MS_IRR_FLOWS = [-70000, 12000, 15000, 18000, 21000, 26000]
MONTHLY = [-1000] + [90] * 12
I_MONTH = period_rate(12, "monthly")
IRR_MONTH = root(MONTHLY, 0.0, 0.1)
NEVER = [-100, 10, 10]
X_NEVER = (-1 + math.sqrt(41)) / 2  # 10x^2 + 10x - 100 = 0
INTS = [-1000, 300, 400, 500, 200]

CASES = [
    dict(
        id="published_numpy_npv_8_percent",
        kind="typical",
        args=args([-40000, 5000, 8000, 12000, 30000], 8),
        expected={
            "npv": 3065.22267,
            "discount_rate_per_period": 0.08,
            "payback_status": "reached",
            "payback_periods": 4,
            "payback_years": 4.0,
            "payback_falls_below_zero_again_at": None,
        },
        tol={"rel": 1e-9},
        field_tol={"npv": {"abs": 5e-6}},
        units=UNITS,
        source=NUMPY + ": npf.npv(0.08, [-40000, 5000, 8000, 12000, 30000]).round(5) = 3065.22267",
        status="confirmed",
        note="-40000 + 5000/1.08 + 8000/1.08^2 + 12000/1.08^3 + 30000/1.08^4 = -40000 + 4629.630 + 6858.711 + 9525.986 + "
        "22050.896 = 3065.223 (published 3065.22267; same t = 0 convention as Microsoft NPV example 2). Cumulative "
        "-40000, -35000, -27000, -15000, +15000: payback at period 4, 4 years.",
    ),
    dict(
        id="published_microsoft_npv_loss_in_year_6",
        kind="typical",
        args=args(MS_LOSS, 8),
        expected={
            "npv": -3749.47,
            "irr_per_period": root(MS_LOSS, 0.0, 0.08),
            "irr_annual": root(MS_LOSS, 0.0, 0.08),
            "rates_per_period.0": root(MS_LOSS, -0.9, -0.1),
            "rates_per_period.1": root(MS_LOSS, 0.0, 0.08),
            "rates_per_period.2": "absent",
            "payback_periods": 5,
            "payback_falls_below_zero_again_at": None,
        },
        tol={"rel": 1e-7},
        field_tol={"npv": {"abs": 0.005}},
        units=UNITS,
        source=MS_NPV + ": =NPV(8%, 8000..14500, -9000) + (-40000) = (3,749.47); rates by bisection on the same NPV equation",
        status="confirmed",
        note="Microsoft example 2 with a 9000 loss in year 6: published NPV -3749.47 at 8 % (without the loss 1922.06). "
        "The flows change sign twice, so NPV = 0 has two roots: at i = 0 the sum is +4700 and at 8 % it is -3749 (root "
        "between, 4.144 %), and as i -> -1 the -9000 x^6 term dominates (second root, -58.39 %). One root is at or above "
        "zero, so it is the IRR. Cumulative -32000, -22800, -12800, -800, +13700, +4700: payback at 5, never below zero again.",
    ),
    dict(
        id="published_microsoft_irr_five_years",
        kind="typical",
        args=args(MS_IRR_FLOWS, 10),
        expected={"irr_per_period": 0.087, "irr_annual": 0.087, "payback_status": "reached", "payback_periods": 5},
        tol={"abs": 5e-4},
        units=UNITS,
        source=MS_IRR + ": =IRR(A2:A7) = 8.7 % after five years",
        status="confirmed",
        note="-70000, 12000, 15000, 18000, 21000, 26000: one sign change, one root. Bisection on the NPV equation gives "
        f"{root(MS_IRR_FLOWS, 0, 0.5):.6f}; published 8.7 % (tolerance 0.05 %, the published rounding). Cumulative "
        "-58000, -43000, -25000, -4000, +22000: payback at period 5.",
    ),
    dict(
        id="published_microsoft_irr_four_years_negative",
        kind="nonlinear",
        args=args(MS_IRR_FLOWS[:5], 10),
        expected={"irr_per_period": -0.021, "payback_status": "not_reached", "payback_periods": None, "payback_years": None},
        direct_expected={"irr_per_period": -0.021, "payback_status": "not_reached"},
        tol={"abs": 5e-4},
        units=UNITS,
        source=MS_IRR + ": =IRR(A2:A6) = -2.1 % after four years",
        status="confirmed",
        note="Four years only: the returns 66000 do not repay 70000, so the single rate is negative, "
        f"{root(MS_IRR_FLOWS[:5], -0.5, 0):.6f} by bisection (published -2.1 %). A single negative rate is still the IRR. "
        "The cumulative flow ends at -4000: payback not reached. The tool returns null periods and years; payback_analysis "
        "returns len(flows) and +inf, so the direct channel checks only the status.",
    ),
    dict(
        id="published_numpy_irr_28_percent",
        kind="typical",
        args=args([-100, 39, 59, 55, 20], 10),
        expected={"irr_per_period": 0.28095, "rates_per_period.0": 0.28095, "rates_per_period.1": "absent"},
        tol={"abs": 5e-6},
        units=UNITS,
        source=NUMPY + ": round(npf.irr([-100, 39, 59, 55, 20]), 5) = 0.28095",
        status="confirmed",
        note=f"One sign change, one root; bisection on the NPV equation gives {root([-100, 39, 59, 55, 20], 0, 1):.7f}.",
    ),
    dict(
        id="nonlinear_two_positive_roots_no_irr",
        kind="nonlinear",
        args=args([-100, 230, -132], 15),
        expected={
            "npv": -100 + 230 / 1.15 - 132 / 1.15**2,
            "irr_per_period": None,
            "irr_annual": None,
            "rates_per_period.0": 0.1,
            "rates_per_period.1": 0.2,
            "rates_per_period.2": "absent",
            "payback_periods": 1,
            "payback_falls_below_zero_again_at": 2,
        },
        tol={"rel": 1e-9, "abs": 1e-12},
        units=UNITS,
        source=METHOD + "; quadratic roots in closed form",
        status="confirmed",
        note="-100 + 230x - 132x^2 = 0 with x = 1/(1+i): x = (230 +- sqrt(52900 - 52800))/264 = 0.909091 or 0.833333, "
        "i = 10 % and 20 %. Two rates at or above zero: no IRR. NPV at 15 % = -100 + 200 - 99.81096 = 0.18904. "
        "Cumulative -100, 130, -2: payback at 1, below zero again at 2.",
    ),
    dict(
        id="unusual_numpy_irr_two_nonnegative_roots",
        kind="unusual",
        args=args([-5, 10.5, 1, -8, 1], 10),
        expected={
            "irr_per_period": None,
            "rates_per_period.0": root([-5, 10.5, 1, -8, 1], -0.95, -0.5),
            "rates_per_period.1": 0.0886,
            "rates_per_period.2": root([-5, 10.5, 1, -8, 1], 0.5, 1.0),
            "rates_per_period.3": "absent",
        },
        tol={"rel": 1e-7},
        field_tol={"rates_per_period.1": {"abs": 5e-5}},
        units=UNITS,
        source=NUMPY + ": round(npf.irr([-5, 10.5, 1, -8, 1]), 5) = 0.0886 (NumPy returns the root closest to zero)",
        status="confirmed",
        note="Three sign changes. Bisection on the NPV equation: -87.02 %, 8.860 % (the published 0.0886) and 70.96 %. "
        "Two roots are at or above zero, so by the tool's stated rule there is no IRR, where NumPy picks 0.0886.",
    ),
    dict(
        id="typical_monthly_effective_rate",
        kind="typical",
        args=args(MONTHLY, 12, "monthly"),
        expected={
            "discount_rate_per_period": I_MONTH,
            "npv": -1000 + 90 * (1 - (1 + I_MONTH) ** -12) / I_MONTH,
            "irr_per_period": IRR_MONTH,
            "irr_annual": (1 + IRR_MONTH) ** 12 - 1,
            "payback_periods": 12,
            "payback_years": 1.0,
        },
        tol={"rel": 1e-9},
        units=UNITS,
        source=METHOD + "; effective monthly rate (1 + r)^(1/12) - 1 and the level annuity factor (1 - (1+i)^-n)/i",
        status="confirmed",
        note="12 % a year effective: i = 1.12^(1/12) - 1 = 0.00948879 per month (r/12 = 0.01 would be the nominal "
        "convention). NPV = -1000 + 90 x 11.291516 = 16.2364. Monthly IRR by bisection 1.20435 %, annual (1+m)^12 - 1 = "
        "15.449 %. Cumulative -1000 + 90k reaches +80 at k = 12: payback 12 periods = 1.0 year.",
    ),
    dict(
        id="limit_payback_cumulative_exactly_zero",
        kind="limit",
        args=args([-100, 50, 50], 0),
        expected={
            "npv": 0.0,
            "irr_per_period": 0.0,
            "payback_status": "reached",
            "payback_periods": 2,
            "payback_years": 2.0,
        },
        tol={"rel": 1e-9, "abs": 1e-9},
        units=UNITS,
        source=METHOD,
        status="confirmed",
        note="At 0 % the NPV is the plain sum, 0. 50x^2 + 50x - 100 = 0 gives x = 1 (and x = -2, not a rate): IRR 0. "
        "Cumulative -100, -50, 0: zero counts as paid back (>= 0), at period 2.",
    ),
    dict(
        id="limit_double_root_one_rate",
        kind="limit",
        args=args([-1, 2, -1], 10),
        expected={
            "npv": -1 + 2 / 1.1 - 1 / 1.21,
            "irr_per_period": 0.0,
            "rates_per_period.0": 0.0,
            "rates_per_period.1": "absent",
            "payback_periods": 1,
            "payback_falls_below_zero_again_at": None,
        },
        tol={"rel": 1e-9},
        field_tol={"irr_per_period": {"abs": 1e-6}, "rates_per_period.0": {"abs": 1e-6}},
        units=UNITS,
        source=METHOD + "; -(x - 1)^2 has the double root x = 1",
        status="confirmed",
        note="-1 + 2x - x^2 = -(x - 1)^2: one rate, 0 (a double root, which touches zero without a sign change; "
        "tolerance 1e-6, about the square root of double precision). NPV at 10 % = -1 + 1.818182 - 0.826446 = -0.008264. "
        "Cumulative -1, 1, 0: payback at 1; 0 is not below zero.",
    ),
    dict(
        id="limit_rate_minus_99_percent",
        kind="limit",
        args=args([-1, 1], -99),
        expected={"discount_rate_per_period": -0.99, "npv": 99.0, "irr_per_period": 0.0, "payback_periods": 1},
        tol={"rel": 1e-9, "abs": 1e-12},
        units=UNITS,
        source=METHOD + "; tool schema minimum -99 % per year",
        status="confirmed",
        note="At the schema minimum the discount factor is 1/(1 - 0.99) = 100: NPV = -1 + 100 = 99. -1 + x = 0: IRR 0.",
    ),
    dict(
        id="limit_rate_1000_percent",
        kind="limit",
        args=args([-100, 300], 1000),
        expected={"npv": -100 + 300 / 11, "irr_per_period": 2.0, "irr_annual": 2.0},
        tol={"rel": 1e-9},
        units=UNITS,
        source=METHOD + "; tool schema maximum 1000 % per year",
        status="confirmed",
        note="At the schema maximum i = 10: NPV = -100 + 300/11 = -72.7273. -100 + 300x = 0: x = 1/3, IRR = 200 %.",
    ),
    dict(
        id="unusual_no_investment_payback_not_applicable",
        kind="unusual",
        args=args([100, -50], 10),
        expected={
            "npv": 100 - 50 / 1.1,
            "irr_per_period": -0.5,
            "payback_status": "not_applicable",
            "payback_periods": None,
            "payback_years": None,
        },
        tol={"rel": 1e-9},
        units=UNITS,
        source=METHOD + "; PRO-142 rule: no payback when the cumulative is never below zero",
        status="confirmed",
        note="A loan-like stream: cumulative 100, 50 is never below zero, so payback is not applicable (not 0). "
        "100 - 50x = 0: x = 2, a single rate of -50 %, which is given. NPV 100 - 45.4545 = 54.5455.",
    ),
    dict(
        id="unusual_never_pays_back",
        kind="unusual",
        args=args(NEVER, 5),
        expected={
            "irr_per_period": 1 / X_NEVER - 1,
            "payback_status": "not_reached",
            "payback_periods": None,
            "payback_years": None,
        },
        direct_expected={"irr_per_period": 1 / X_NEVER - 1, "payback_status": "not_reached"},
        tol={"rel": 1e-9},
        units=UNITS,
        source=METHOD,
        status="confirmed",
        note="10x^2 + 10x - 100 = 0: x = (-1 + sqrt(41))/2 = 2.70156, IRR = 1/x - 1 = -62.98 %. Cumulative -100, -90, -80: "
        "not reached. The tool returns null; payback_analysis returns len(flows) and +inf (direct checks the status).",
    ),
    dict(
        id="unusual_rate_below_minus_99_refused",
        direct_expected={"raises": "ValueError", "match": "discount_rate must be greater than -1"},
        kind="unusual",
        args=args([-100, 110], -100),
        expected={"refused": True},
        refusal_match="discount_rate_percent: must be at least -99 percent",
        units={},
        source="tool schema: discount_rate_percent minimum -99; at -100 % the discount factor 1/(1 + i) is undefined",
        status="confirmed",
        note="-100 % per year is outside the schema: the tool must refuse. calculate_npv accepts -1.0 itself but "
        "discounted_cash_flows then raises (rate must be > -1).",
    ),
    dict(
        id="unusual_single_flow_refused",
        channels=("mcp",),
        schema_only="the tool needs two or more flows; NPV of one flow is defined and the function computes it",
        kind="unusual",
        args=args([-100], 10),
        expected={"refused": True},
        refusal_match="cash_flows: must have at least 2 items",
        units={},
        source="tool schema: cash_flows minItems 2 (a single flow has no return)",
        status="confirmed",
        note="One flow has no payback and no rate; the tool must refuse.",
    ),
    dict(
        id="unusual_nan_flow_direct",
        kind="unusual",
        channels=("direct",),
        args=args([-100, 60, 60], 10),
        direct_args=args([-100, float("nan"), 60], 10),
        expected={"raises": "FinancialCalculationError", "match": "cashflows[1] must be finite"},
        units={},
        source="closed form: a missing (NaN) flow has no NPV; financial._require_finite_cashflows",
        status="confirmed",
        note="NaN must raise, not act as a zero month. The function raises FinancialCalculationError (an Exception, "
        "not a ValueError subclass).",
    ),
    dict(
        id="unusual_numpy_integer_inputs_direct",
        kind="unusual",
        channels=("direct",),
        args=args(INTS, 10),
        direct_args=lambda: dict(
            cash_flows=[__import__("numpy").int64(v) for v in INTS],
            discount_rate_percent=__import__("numpy").int64(10),
            period="annual",
        ),
        expected={
            "npv": npv(INTS, 0.10),
            "irr_per_period": root(INTS, 0, 1),
            "payback_periods": 3,
            "payback_years": 3.0,
        },
        tol={"rel": 1e-9},
        units=UNITS,
        source=METHOD,
        status="confirmed",
        note="The tool example with every input a numpy.int64. NPV = -1000 + 272.727 + 330.579 + 375.657 + 136.603 = "
        "115.566; IRR 15.32 %; cumulative -700, -300, +200: payback at 3 (interpolated textbook payback 2.6 years).",
    ),
]


def direct(a):
    import numpy as np

    from worldenergydata.common.finance import internal_rates_of_return, select_internal_rate
    from worldenergydata.fdas.core.financial import _annual_rate, calculate_npv, payback_analysis

    flows = np.asarray(a["cash_flows"])
    period = a["period"]
    out = {"npv": float(calculate_npv(flows, a["discount_rate_percent"] / 100, period))}
    rates = internal_rates_of_return(flows)
    try:
        irr = select_internal_rate(rates)[0]
    except ValueError:
        irr = None
    out.update(
        irr_per_period=irr,
        irr_annual=None if irr is None else _annual_rate(irr, period),
        rates_per_period=list(rates),
    )
    pb = payback_analysis(flows, period)
    out.update(
        payback_status=pb.status,
        payback_periods=pb.periods,
        payback_years=pb.years,
        payback_falls_below_zero_again_at=pb.falls_below_zero_again_at,
    )
    return out
