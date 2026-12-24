"""wind_lcoe: independent cases. Fixed charge rate method, LCOE = (FCR x CapEx + OpEx) / AEPnet."""

TOOL = "wind_lcoe"
FUNCTION = "digitalmodel.wind_energy.costing.lcoe_fcr"
UNITS_AND_DEFAULTS = [
    "capex_usd_per_kw: tool USD/kW, function USD/kW - agree",
    "opex_usd_per_kw_yr: tool USD/kW per year, function USD/kW per year - agree",
    "net_energy_mwh_per_mw_yr: tool MWh/MW per year, function net_mwh_per_mw_yr MWh/MW per year - agree",
    "fixed_charge_rate_percent: tool percent; function lcoe_fcr(fcr) takes a fraction - the adapter divides by 100",
    "no defaults in either the tool or the function - agree",
    "the function returns only the LCOE; the split and the capacity factor are tool-only fields",
]
HOURS = 8760
DIRECT_FIELDS = {"lcoe_usd_per_mwh"}


def fcr(capex, opex, energy, rate_percent):
    # LCOE [USD/MWh] = (FCR [1/yr] x CapEx [USD/kW] + OpEx [USD/kW/yr]) / (AEP [MWh/MW/yr] / 1000 [kW/MW]).
    capital = rate_percent / 100 * capex / (energy / 1000)
    operating = opex / (energy / 1000)
    return {
        "lcoe_usd_per_mwh": capital + operating,
        "capital_part_usd_per_mwh": capital,
        "operating_part_usd_per_mwh": operating,
        "net_capacity_factor_percent": 100 * energy / HOURS,
    }


def args(capex, opex, energy, rate):
    return dict(
        capex_usd_per_kw=capex,
        opex_usd_per_kw_yr=opex,
        net_energy_mwh_per_mw_yr=energy,
        fixed_charge_rate_percent=rate,
    )


UNITS = {
    "lcoe_usd_per_mwh": "USD/MWh",
    "capital_part_usd_per_mwh": "USD/MWh",
    "operating_part_usd_per_mwh": "USD/MWh",
    "net_capacity_factor_percent": "percent",
}
METHOD = (
    "closed form: LCOE = (CapEx x FCR + OpEx) / (AEPnet / 1000), NREL Cost of Wind Energy Review "
    "2024 Edition (NREL/PR-5000-91775) slide 15, after Short, Packey and Holt (1995) NREL/TP-462-5173"
)
REVIEW = "published: NREL Cost of Wind Energy Review 2024 Edition (NREL/PR-5000-91775), slide 7"


def published(case_id, kind, capex, rate, opex, energy, lcoe, status, project):
    return dict(
        id=case_id,
        kind=kind,
        args=args(capex, opex, energy, rate),
        expected={"lcoe_usd_per_mwh": lcoe},
        tol={"abs": 0.5},
        units={"lcoe_usd_per_mwh": "USD/MWh"},
        source=f"{REVIEW}, {project}: LCOE {lcoe} USD/MWh (whole dollars)",
        status=status,
        note=f"Slide 7 inputs CapEx {capex} USD/kW, FCR {rate} %, OpEx {opex} USD/kW/yr, "
        f"AEPnet {energy} MWh/MW/yr; ({rate / 100} x {capex} + {opex}) / {energy / 1000} = "
        f"{fcr(capex, opex, energy, rate)['lcoe_usd_per_mwh']:.2f}, published {lcoe}. "
        "Tolerance 0.5 USD/MWh is the rounding of the published figure.",
    )


CASES = [
    # One source only: the research-hub abstract describes the same report and gives no cost or LCOE value,
    # so it is not independent corroboration (README rule: fewer than two sources -> assumed).
    published("published_nrel_land_based", "typical", 1968, 6.5, 43, 4104, 42, "assumed",
              "land-based utility-scale reference project (slides 7 and 15 of the report only)"),
    published("published_nrel_offshore_fixed", "typical", 5411, 6.76, 135, 4295, 117, "assumed",
              "offshore fixed-bottom reference project (slides 7 and 15 of the report only)"),
    published("published_nrel_offshore_floating", "typical", 7349, 6.76, 108, 3346, 181, "assumed",
              "offshore floating reference project (slides 7 and 15 of the report only)"),
    published("published_nrel_residential", "typical", 8665, 6.68, 41, 2580, 240, "assumed",
              "residential single-turbine distributed project (slides 7 and 15 of the report only)"),
    dict(
        id="typical_round_numbers",
        kind="typical",
        args=args(1500, 40, 3504, 8),
        expected=fcr(1500, 40, 3504, 8),
        tol={"rel": 1e-9},
        units=UNITS,
        source=METHOD,
        status="confirmed",
        note="3504 MWh/MW/yr is a 40 % capacity factor. Capital 0.08 x 1500 = 120 USD/kW/yr; "
        "(120 + 40) / 3.504 = 45.662100 USD/MWh, of which 34.246575 capital and 11.415525 operating.",
    ),
    dict(
        id="limit_full_output_8760",
        kind="limit",
        args=args(2000, 50, 8760, 10),
        expected=fcr(2000, 50, 8760, 10),
        tol={"rel": 1e-9},
        units=UNITS,
        source=METHOD,
        status="confirmed",
        note="Upper schema limit 8760 MWh/MW/yr = 100 % capacity factor. (0.10 x 2000 + 50) / 8.76 = 28.538813 USD/MWh.",
    ),
    dict(
        id="limit_minimum_energy_1",
        kind="limit",
        args=args(1000, 30, 1, 5),
        expected=fcr(1000, 30, 1, 5),
        tol={"rel": 1e-9},
        units=UNITS,
        source=METHOD,
        status="confirmed",
        note="Lower schema limit 1 MWh/MW/yr: (0.05 x 1000 + 30) / 0.001 = 80,000 USD/MWh; "
        "capacity factor 100/8760 = 0.0114155 %.",
    ),
    dict(
        id="nonlinear_inverse_energy",
        kind="nonlinear",
        args=args(3000, 90, 1752, 7),
        expected=fcr(3000, 90, 1752, 7),
        tol={"rel": 1e-9},
        units=UNITS,
        source=METHOD,
        status="confirmed",
        note="LCOE is inversely proportional to energy: halving 3504 to 1752 doubles the cost. "
        "(0.07 x 3000 + 90) / 1.752 = 171.232877 USD/MWh.",
    ),
    dict(
        id="unusual_zero_capex_and_rate",
        kind="unusual",
        args=args(0, 60, 3000, 0),
        expected=fcr(0, 60, 3000, 0),
        tol={"rel": 1e-9, "abs": 1e-12},
        units=UNITS,
        source=METHOD,
        status="confirmed",
        note="Zero capital and zero rate are inside the limits: only OpEx remains, 60 / 3.0 = 20 USD/MWh; capital part 0.",
    ),
    dict(
        id="unusual_zero_opex",
        kind="unusual",
        args=args(4000, 0, 4000, 6.5),
        expected=fcr(4000, 0, 4000, 6.5),
        tol={"rel": 1e-9, "abs": 1e-12},
        units=UNITS,
        source=METHOD,
        status="confirmed",
        note="0.065 x 4000 / 4.0 = 65 USD/MWh, all capital.",
    ),
    dict(
        id="unusual_energy_above_8760_refused",
        channels=("mcp",),
        schema_only="the tool's schema maximum of 8760 MWh/MW/yr; lcoe_fcr checks only that energy is positive and computes",
        kind="unusual",
        args=args(2000, 50, 8761, 7),
        expected={"refused": True},
        refusal_match="net_energy_mwh_per_mw_yr: must be at most 8760",
        units={},
        source="tool schema: net_energy_mwh_per_mw_yr maximum 8760 (more than one MWh per MW-hour is impossible)",
        status="confirmed",
        note="8761 MWh/MW/yr exceeds the 8,760 hours of the tool's 365-day year (capacity factor 8761 / 8760 = "
        "100.0114 %), so the tool must refuse. The limit follows that 365-day convention: over a 366-day year "
        "(8,784 h) the same energy is 8761 / 8784 = 99.7382 %.",
    ),
    dict(
        id="unusual_nan_energy_direct",
        kind="unusual",
        channels=("direct",),
        args=args(2000, 50, 3000, 7),
        direct_args=args(2000, 50, float("nan"), 7),
        expected={"raises": "ValueError", "match": "net_mwh_per_mw_yr must be finite"},
        units={},
        source="closed form: a NaN energy has no LCOE; the function should refuse it",
        status="confirmed",
        note="NaN must raise, not return NaN.",
    ),
    dict(
        id="unusual_numpy_integer_inputs_direct",
        kind="unusual",
        channels=("direct",),
        args=args(1500, 40, 3504, 8),
        direct_args=lambda: {k: __import__("numpy").int64(v) for k, v in args(1500, 40, 3504, 8).items()},
        expected={"lcoe_usd_per_mwh": fcr(1500, 40, 3504, 8)["lcoe_usd_per_mwh"]},
        tol={"rel": 1e-9},
        units={"lcoe_usd_per_mwh": "USD/MWh"},
        source=METHOD,
        status="confirmed",
        note="Same as typical_round_numbers with every input a numpy.int64; the result must not change.",
    ),
]


def direct(a):
    from digitalmodel.wind_energy.costing import lcoe_fcr

    lcoe = lcoe_fcr(
        a["capex_usd_per_kw"],
        a["opex_usd_per_kw_yr"],
        a["net_energy_mwh_per_mw_yr"],
        a["fixed_charge_rate_percent"] / 100,
    )
    return {"lcoe_usd_per_mwh": float(lcoe) if lcoe == lcoe else lcoe}
