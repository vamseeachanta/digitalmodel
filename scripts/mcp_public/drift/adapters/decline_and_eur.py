import calendar
from datetime import datetime
from digitalmodel.marine_ops.reservoir.modeling import (
    ProductionForecast,
    ProductionData,
)
from digitalmodel.production_engineering.marginal_well_economics import monthly_rate

DAYS_PER_YEAR = 365.25


def run(a):
    rates = a["monthly_oil_rate_bopd"]
    y0, m0 = map(int, a["first_month"].split("-"))
    months = [
        ((y0 * 12 + m0 - 1 + i) // 12, (y0 * 12 + m0 - 1 + i) % 12 + 1)
        for i in range(len(rates))
    ]
    pf = ProductionForecast()
    pf.add_production_data(
        [
            ProductionData("w", datetime(y, m, 1), oil_rate=r)
            for (y, m), r in zip(months, rates)
        ]
    )
    p = pf.arps_decline_analysis(a["model"])
    qi, d_day, b = (
        float(p["initial_rate"]),
        float(p["decline_rate"]),
        p["hyperbolic_exponent"],
    )
    di = d_day * DAYS_PER_YEAR
    # glue (no Python function): history volume, month loop to economic limit, every-12th-month table
    produced = sum(r * calendar.monthrange(y, m)[1] for (y, m), r in zip(months, rates))
    remaining, monthly, reached = 0.0, [], False
    for step in range(1, a["max_forecast_months"] + 1):
        q = monthly_rate(qi, di, b, len(rates) - 1 + step)
        if q <= a["economic_limit_bopd"]:
            reached = True
            break
        remaining += q * DAYS_PER_YEAR / 12.0
        monthly.append(
            {
                "forecast_month": step,
                "oil_rate_bopd": q,
                "cumulative_forecast_oil_bbl": remaining,
            }
        )
    fc = [r for r in monthly if r["forecast_month"] % 12 == 0]
    if monthly and monthly[-1] not in fc:
        fc.append(monthly[-1])
    return {
        "model": a["model"],
        "initial_rate_qi_bopd": qi,
        "nominal_decline_di_per_year": di,
        "b_exponent": b,
        "r_squared": float(p["r_squared"]),
        "eur_bbl": produced + remaining,
        "produced_in_history_bbl": produced,
        "remaining_bbl": remaining,
        "economic_limit_reached": reached,
        "months_to_economic_limit": len(monthly) if reached else None,
        "forecast": fc,
    }
