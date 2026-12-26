"""decline_and_eur: independent cases. Arps (1945) exponential and harmonic rate laws; exact synthetic histories and an OLS fit written out."""

import calendar
import math

TOOL = "decline_and_eur"
FUNCTION = (
    "digitalmodel.marine_ops.reservoir.modeling.ProductionForecast.arps_decline_analysis "
    "+ digitalmodel.production_engineering.marginal_well_economics.monthly_rate"
)
UNITS_AND_DEFAULTS = [
    "monthly_oil_rate_bopd: tool bbl/day monthly averages, function ProductionData.oil_rate STB/day - agree",
    "nominal_decline_di_per_year: tool 1/yr; arps_decline_analysis returns decline_rate per day - the tool (and the adapter) "
    "multiply by 365.25; monthly_rate takes decline_rate_per_yr - agree",
    "time base: fit on elapsed calendar days from the first day of first_month (tool and function agree); forecast in "
    "uniform 365.25/12-day months (tool, stated in its assumptions)",
    "model: tool requires exponential or harmonic, no default; function decline_type defaults to 'exponential' and also "
    "offers 'hyperbolic' with b_factor default 0.5, which the tool does not expose",
    "minimum history: tool 6 positive months (schema minItems 6 and crossCheck); function 3 positive points - differ, "
    "the tool is stricter",
    "flat history: the tool refuses constant rates; the function returns decline 0 and R2 1.0 - differ, both stated",
    "fit: tool least squares on ln(q/q_ref) or q_min/q; function on ln(q0/q) or q0/q - 1; same normal equations, "
    "so the same qi and D apart from rounding - agree",
    "economic_limit_bopd (> 0) and max_forecast_months (1 to 600) are tool-only; the function has no economic limit",
]

DAYS_PER_MONTH = 365.25 / 12
DIRECT_FIELDS = {
    "initial_rate_qi_bopd",
    "nominal_decline_di_per_year",
    "r_squared",
    "eur_bbl",
    "produced_in_history_bbl",
    "remaining_bbl",
    "economic_limit_reached",
    "months_to_economic_limit",
}
UNITS = {
    "initial_rate_qi_bopd": "bbl/day",
    "nominal_decline_di_per_year": "1/yr",
    "r_squared": "-",
    "eur_bbl": "bbl",
    "produced_in_history_bbl": "bbl",
    "remaining_bbl": "bbl",
    "economic_limit_reached": "-",
    "months_to_economic_limit": "months",
}
METHOD = (
    "closed form: Arps (1945) as cited; rate laws q = qi exp(-Di t) and q = qi / (1 + Di t) as given by Rahaman et al. "
    "(2025), arXiv:2505.12333, Eqs. (1) and (4), and Paroissin (2024), arXiv:2411.02033, Eq. (1); the forecast is "
    "the tool's stated monthly sum (rate at the start of each 365.25/12-day month while above the limit)"
)


def months(first, n):
    y, m = map(int, first.split("-"))
    out = []
    for i in range(n):
        k = y * 12 + m - 1 + i
        out.append((k // 12, k % 12 + 1))
    return out


def day_offsets(first, n):
    ms = months(first, n)
    offsets, total = [], 0
    for y, m in ms:
        offsets.append(total)
        total += calendar.monthrange(y, m)[1]
    return offsets


def law(model, qi, d_per_yr, years):
    return qi * math.exp(-d_per_yr * years) if model == "exponential" else qi / (1 + d_per_yr * years)


def history(model, first, n, qi, d_per_yr):
    """Exact Arps rates on the first day of each calendar month."""
    return [law(model, qi, d_per_yr, t / 365.25) for t in day_offsets(first, n)]


def forecast(model, qi, d_per_yr, n, limit, cap):
    """Months k = n, n+1, ... (k/12 years from first_month) while q_k > limit, at most cap months."""
    if model == "exponential":
        # q_k > L  <=>  k < 12 ln(qi/L) / D ; geometric sum with ratio r = exp(-D/12)
        k_end = math.ceil(12 * math.log(qi / limit) / d_per_yr)
        r = math.exp(-d_per_yr / 12)
    else:
        # q_k > L  <=>  k < 12 (qi/L - 1) / D
        k_end = math.ceil(12 * (qi / limit - 1) / d_per_yr)
    producing = max(0, k_end - n)
    count = min(producing, cap)
    if model == "exponential":
        remaining = qi * r ** n * (1 - r ** count) / (1 - r) * DAYS_PER_MONTH
    else:
        remaining = math.fsum(law(model, qi, d_per_yr, k / 12) for k in range(n, n + count)) * DAYS_PER_MONTH
    reached = producing < cap
    return remaining, reached, (count if reached else None)


def produced(first, rates):
    return math.fsum(q * calendar.monthrange(y, m)[1] for (y, m), q in zip(months(first, len(rates)), rates))


def exact(model, first, n, qi, d_per_yr, limit, cap):
    rates = history(model, first, n, qi, d_per_yr)
    remaining, reached, count = forecast(model, qi, d_per_yr, n, limit, cap)
    past = produced(first, rates)
    a = dict(first_month=first, monthly_oil_rate_bopd=rates, model=model, economic_limit_bopd=limit, max_forecast_months=cap)
    e = dict(
        initial_rate_qi_bopd=qi,
        nominal_decline_di_per_year=d_per_yr,
        r_squared=1.0,
        eur_bbl=past + remaining,
        produced_in_history_bbl=past,
        remaining_bbl=remaining,
        economic_limit_reached=reached,
        months_to_economic_limit=count,
    )
    return a, e


def ols_harmonic(first, rates, limit, cap):
    """Ordinary least squares of 1/q on calendar days (zero months left out), then the same forecast."""
    xs = [t for t, q in zip(day_offsets(first, len(rates)), rates) if q > 0]
    qs = [q for q in rates if q > 0]
    ys = [1 / q for q in qs]
    n = len(xs)
    mx, my = math.fsum(xs) / n, math.fsum(ys) / n
    slope = math.fsum((x - mx) * (y - my) for x, y in zip(xs, ys)) / math.fsum((x - mx) ** 2 for x in xs)
    a0 = my - slope * mx  # 1/qi
    qi, d_day = 1 / a0, slope / a0
    fitted = [qi / (1 + d_day * x) for x in xs]
    mean = math.fsum(qs) / n
    r2 = 1 - math.fsum((q - f) ** 2 for q, f in zip(qs, fitted)) / math.fsum((q - mean) ** 2 for q in qs)
    d_yr = d_day * 365.25
    remaining, reached, count = forecast("harmonic", qi, d_yr, len(rates), limit, cap)
    past = produced(first, rates)
    return dict(
        initial_rate_qi_bopd=qi,
        nominal_decline_di_per_year=d_yr,
        r_squared=r2,
        eur_bbl=past + remaining,
        produced_in_history_bbl=past,
        remaining_bbl=remaining,
        economic_limit_reached=reached,
        months_to_economic_limit=count,
    )


EXP24 = exact("exponential", "2019-03", 24, 2500.0, 0.30, 40, 600)
HARM36 = exact("harmonic", "2010-07", 36, 1200.0, 0.9, 25, 600)
CAPPED = exact("exponential", "2001-01", 8, 800.0, 0.2, 10, 12)
BELOW = exact("exponential", "2015-01", 12, 300.0, 1.2, 150, 600)
STEEP = exact("exponential", "2022-02", 6, 5000.0, 6.0, 5, 600)
NOISY = dict(
    first_month="2016-11",
    monthly_oil_rate_bopd=[1520, 1405, 1330, 1236, 1180, 1102, 1061, 1003, 958, 921, 880, 852, 815, 790],
    model="harmonic",
    economic_limit_bopd=100,
    max_forecast_months=480,
)

# Shut-in month: exact exponential history with month 4 (index 3) shut in.
_SHUT = history("exponential", "2012-05", 8, 950.0, 0.4)
_SHUT[3] = 0
_SHUT_REM, _SHUT_REACHED, _SHUT_COUNT = forecast("exponential", 950.0, 0.4, 8, 30, 600)
SHUT = dict(first_month="2012-05", monthly_oil_rate_bopd=_SHUT, model="exponential", economic_limit_bopd=30, max_forecast_months=600)
# Five positive months of seven: too few for the tool, enough (>= 3) for the function.
_FEW = history("harmonic", "2005-09", 7, 640.0, 1.5)
_FEW[0] = 0
_FEW[4] = 0
FEW = dict(first_month="2005-09", monthly_oil_rate_bopd=_FEW, model="harmonic", economic_limit_bopd=20, max_forecast_months=600)
FLAT = dict(first_month="2018-01", monthly_oil_rate_bopd=[500.0] * 9, model="exponential", economic_limit_bopd=50, max_forecast_months=600)
RISING = dict(EXP24[0], monthly_oil_rate_bopd=list(reversed(EXP24[0]["monthly_oil_rate_bopd"])))


def _numpy_exp24():
    import numpy as np

    a = dict(EXP24[0])
    a["monthly_oil_rate_bopd"] = [np.float64(q) for q in a["monthly_oil_rate_bopd"]]
    a["economic_limit_bopd"] = np.int64(40)
    a["max_forecast_months"] = np.int64(600)
    return a


CASES = [
    dict(
        id="typical_exponential_24_months_leap_year",
        kind="typical",
        args=EXP24[0],
        expected=EXP24[1],
        tol={"rel": 1e-9},
        field_tol={"r_squared": {"abs": 1e-9}},
        units=UNITS,
        source=METHOD,
        status="confirmed",
        note="qi 2500 bbl/d, Di 0.30/yr, 24 calendar months from 2019-03 (Feb 2020 has 29 days), rates exact on day offsets. "
        "Limit 40: q_k > 40 for k < 12 ln(62.5)/0.3 = 165.41, so forecast months k = 24..165, 142 months. "
        "Remaining = 2500 r^24 (1 - r^142)/(1 - r) x 30.4375 with r = exp(-0.025). The continuous Arps integral over the "
        "same span, (q_24 - q_166)/D, is about 1.25 % lower: the tool sums start-of-month rates.",
    ),
    dict(
        id="typical_harmonic_36_months",
        kind="typical",
        args=HARM36[0],
        expected=HARM36[1],
        tol={"rel": 1e-9},
        field_tol={"r_squared": {"abs": 1e-9}},
        units=UNITS,
        source=METHOD,
        status="confirmed",
        note="qi 1200, Di 0.9/yr harmonic, 36 months from 2010-07. q_k > 25 for k < 12 (48 - 1)/0.9 = 626.67: k = 36..626, "
        "591 months < cap 600, so the limit is reached. Remaining = 30.4375 x sum 1200/(1 + 0.075 k).",
    ),
    dict(
        id="typical_harmonic_least_squares_noisy",
        kind="typical",
        args=NOISY,
        expected=ols_harmonic(NOISY["first_month"], NOISY["monthly_oil_rate_bopd"], 100, 480),
        tol={"rel": 1e-8},
        field_tol={"r_squared": {"rel": 1e-8}},
        units=UNITS,
        source="closed form: ordinary least squares of 1/q on time for harmonic decline, as in Rahaman et al. (2025), "
        "arXiv:2505.12333, Eq. (12) (1/q = 0.0002 t + 0.0508); R2 on rates; " + METHOD,
        status="confirmed",
        note="Integer monthly rates 1520 ... 790 over 14 months from 2016-11. Slope s and intercept a of 1/q on calendar days "
        "by the normal equations; qi = 1/a, D = s/a per day, x 365.25 per year; R2 = 1 - SSres/SStot on the rates. "
        "Then the same monthly forecast to 100 bbl/d, cap 480.",
    ),
    dict(
        id="limit_forecast_cap_before_economic_limit",
        kind="limit",
        args=CAPPED[0],
        expected=CAPPED[1],
        tol={"rel": 1e-9},
        field_tol={"r_squared": {"abs": 1e-9}},
        units=UNITS,
        source=METHOD,
        status="confirmed",
        note="qi 800, Di 0.2/yr, 8 months; limit 10 is reached only at k = 12 ln 80 / 0.2 = 262.9, far beyond the 12-month cap. "
        "EUR stops at k = 8..19: remaining = 800 r^8 (1 - r^12)/(1 - r) x 30.4375, r = exp(-0.2/12); "
        "economic_limit_reached false, months_to_economic_limit null.",
    ),
    dict(
        id="limit_history_already_below_economic_limit",
        kind="limit",
        args=BELOW[0],
        expected=BELOW[1],
        tol={"rel": 1e-9, "abs": 1e-9},
        field_tol={"r_squared": {"abs": 1e-9}},
        units=UNITS,
        source=METHOD,
        status="confirmed",
        note="qi 300, Di 1.2/yr, 12 months; the first forecast month k = 12 has q = 300 e^-1.2 = 90.36 < 150: remaining 0, "
        "limit reached after 0 months, EUR = produced history only.",
    ),
    dict(
        id="nonlinear_steep_exponential_six_months",
        kind="nonlinear",
        args=STEEP[0],
        expected=STEEP[1],
        tol={"rel": 1e-9},
        field_tol={"r_squared": {"abs": 1e-9}},
        units=UNITS,
        source=METHOD,
        status="confirmed",
        note="Minimum history of 6 months, Di 6/yr (rate halves in 1.4 months). q_k > 5 for k < 2 ln 1000 = 13.82: k = 6..13, "
        "8 months; remaining = 5000 r^6 (1 - r^8)/(1 - r) x 30.4375, r = e^-0.5, = 248.935 x 2.494945 x 30.4375 = 18,904.122 bbl. "
        "The continuous integral (q_6 - q_14)/D x 365.25 = (248.935 - 4.559) / 6 x 365.25 = 14,876.385 bbl is 21.3 % lower: "
        "with a steep decline the start-of-month sum departs far from it.",
    ),
    dict(
        id="unusual_shut_in_month_left_out",
        kind="unusual",
        args=SHUT,
        expected=dict(
            initial_rate_qi_bopd=950.0,
            nominal_decline_di_per_year=0.4,
            r_squared=1.0,
            produced_in_history_bbl=produced("2012-05", _SHUT),
            remaining_bbl=_SHUT_REM,
            eur_bbl=produced("2012-05", _SHUT) + _SHUT_REM,
            economic_limit_reached=_SHUT_REACHED,
            months_to_economic_limit=_SHUT_COUNT,
        ),
        tol={"rel": 1e-9},
        field_tol={"r_squared": {"abs": 1e-9}},
        units=UNITS,
        source=METHOD,
        status="confirmed",
        note="Exact exponential history (qi 950, Di 0.4/yr, 8 months from 2012-05) with August 2012 shut in (0). The zero month "
        "is left out of the fit, so qi and D are exact; it adds nothing to the produced volume.",
    ),
    dict(
        id="unusual_five_positive_months_refused",
        kind="unusual",
        args=FEW,
        expected={"refused": True},
        refusal_match="at least 6 months must have a rate above zero",
        direct_expected={"initial_rate_qi_bopd": 640.0, "nominal_decline_di_per_year": 1.5},
        tol={"rel": 1e-9},
        units={"initial_rate_qi_bopd": "bbl/day", "nominal_decline_di_per_year": "1/yr"},
        source="tool crossCheck: at least 6 months above zero; function: at least 3 positive points; " + METHOD,
        status="confirmed",
        note="Seven months with the first and fifth shut in leave five positive rates: the tool must refuse. The function "
        "fits them and must return the exact qi 640 and Di 1.5/yr (the fit origin stays on the first, shut-in month).",
    ),
    dict(
        id="unusual_flat_history_refused",
        kind="unusual",
        args=FLAT,
        expected={"refused": True},
        refusal_match="the rates are constant, so there is no decline to fit",
        direct_expected={"initial_rate_qi_bopd": 500.0, "nominal_decline_di_per_year": 0.0, "r_squared": 1.0},
        tol={"rel": 1e-9, "abs": 1e-12},
        units={"initial_rate_qi_bopd": "bbl/day", "nominal_decline_di_per_year": "1/yr"},
        source="closed form: D = 0 for a constant rate, which never reaches an economic limit",
        status="confirmed",
        note="Nine months at 500 bbl/d: no decline. The tool must refuse; the function returns D = 0 with qi 500.",
    ),
    dict(
        id="unusual_rising_rates_refused",
        kind="unusual",
        args=RISING,
        expected={"refused": True},
        refusal_match="does not decline, so it never reaches an economic limit",
        direct_expected={"raises": "ValueError", "match": "Data do not define a positive, nonincreasing Arps fit"},
        units={},
        source="closed form: a rate rising with time gives a negative Arps decline, outside Di > 0",
        status="confirmed",
        note="The 24-month history reversed, so the rate rises: the tool and the function must both refuse.",
    ),
    dict(
        id="unusual_hyperbolic_not_offered_refused",
        kind="unusual",
        channels=("mcp",),
        args=dict(EXP24[0], model="hyperbolic"),
        expected={"refused": True},
        refusal_match="model: must be one of \"exponential\", \"harmonic\"",
        units={},
        source="tool schema: model is exponential or harmonic only (validity_range: a hyperbolic fit is not offered)",
        status="confirmed",
        note="model 'hyperbolic' must be refused by the schema enum.",
    ),
    dict(
        id="unusual_nan_rate_direct",
        kind="unusual",
        channels=("direct",),
        known_gap={"direct": "digitalmodel#6251"},
        args=EXP24[0],
        direct_args=dict(EXP24[0], monthly_oil_rate_bopd=[float("nan")] + EXP24[0]["monthly_oil_rate_bopd"][1:]),
        expected={"raises": "ValueError", "match": "must be finite"},
        units={},
        source="closed form: a NaN rate is not a measured rate; the fit should refuse it",
        status="confirmed",
        note="First month NaN. It must raise, not be treated as a shut-in month (0) and dropped from the fit.",
    ),
    dict(
        id="unusual_numpy_inputs_direct",
        kind="unusual",
        channels=("direct",),
        args=EXP24[0],
        direct_args=_numpy_exp24,
        expected=EXP24[1],
        tol={"rel": 1e-9},
        field_tol={"r_squared": {"abs": 1e-9}},
        units=UNITS,
        source=METHOD,
        status="confirmed",
        note="typical_exponential_24_months_leap_year with numpy.float64 rates, numpy.int64 limit and numpy.int64 cap; "
        "the result must not change.",
    ),
]


def direct(a):
    from datetime import datetime

    from digitalmodel.marine_ops.reservoir.modeling import ProductionData, ProductionForecast
    from digitalmodel.production_engineering.marginal_well_economics import monthly_rate

    rates = a["monthly_oil_rate_bopd"]
    ms = months(a["first_month"], len(rates))
    pf = ProductionForecast()
    pf.add_production_data(
        [ProductionData("well", datetime(y, m, 1), oil_rate=q) for (y, m), q in zip(ms, rates)]
    )
    fit = pf.arps_decline_analysis(a["model"])
    b = fit["hyperbolic_exponent"]
    qi, d_yr = fit["initial_rate"], fit["decline_rate"] * 365.25
    past = sum(q * calendar.monthrange(y, m)[1] for (y, m), q in zip(ms, rates))
    remaining, count, reached = 0.0, 0, False
    for step in range(1, a["max_forecast_months"] + 1):
        q = monthly_rate(qi, d_yr, b, len(rates) - 1 + step)
        if q <= a["economic_limit_bopd"]:
            reached = True
            break
        remaining += q * DAYS_PER_MONTH
        count += 1
    return {
        "initial_rate_qi_bopd": float(qi),
        "nominal_decline_di_per_year": float(d_yr),
        "r_squared": float(fit["r_squared"]),
        "eur_bbl": float(past + remaining),
        "produced_in_history_bbl": float(past),
        "remaining_bbl": float(remaining),
        "economic_limit_reached": reached,
        "months_to_economic_limit": count if reached else None,
    }
