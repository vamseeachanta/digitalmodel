"""Published conventional-unit API RP 11L examples from rsrod3-desk/REPORT.md.

Section 3, cases 1 to 3. Source SHA-256 prefix 8473929399353235.

The public path accepts Fc and string weight, but has no tapered Er input.
Its spring rate uses the single top (largest) rod diameter for the full length.
Published net stroke uses chart stroke less tubing stretch (Fo / kt). The path
has no tubing-stretch term. It subtracts rod stretch from surface stroke and
leaves overtravel at its default because the RP 11L examples do not supply it.
"""

from pathlib import Path

import pytest
import yaml

from digitalmodel.marine_ops.artificial_lift.dynacard.rod_pump.analysis import analyse


API = "api_rp11l_1988_form_example"
TAKACS = "takacs_2003_ch3_well"
GIPSON = "gipson_swaim_1980_design_chain"
CASE_DIR = Path(__file__).with_name("validation_cases")
CASES = [
    yaml.safe_load((CASE_DIR / f"{name}.yaml").read_text(encoding="utf-8"))
    for name in (API, TAKACS, GIPSON)
]
CHART_OUTPUTS = ("PPRL_lb", "MPRL_lb", "PT_in_lb", "PRHP_hp", "CBE_lb")

# Record only observed misses. A result entering its band must produce XPASS.
SPRING = (
    "single top diameter determines spring rate instead of the tapered Er; "
    "a second, smaller cause remains: a Wr-weighted taper Er at E = 3.1e7 psi "
    "still misses the RP 11L Table 4.1 Er by about -0.75 % (modulus or area "
    "basis, not established)"
)
STROKE = "static rod stretch at top diameter, without chart stroke or tubing stretch"
TAPER_STROKE = (
    f"{STROKE}; with the tapered Er supplied, Sp and PD for this case enter "
    "their bands by cancellation: the stroke-method gap and the spring-rate "
    "change offset each other, so a pass there does not validate the stroke method"
)
GIPSON_STROKE = (
    f"{STROKE}; two errors partly cancel here: the stroke-method gap alone "
    "(S - Fo/kr with the published 1/kr = 80.86 in against 108.5 in) is about "
    "-25 %, offset by the stiffer top-diameter spring rate"
)
COMMON_MISSES = {
    "Er_in_per_lb_ft": SPRING,
    "inv_kr_in_per_lb": SPRING,
    "Skr_lb": SPRING,
    "Fo_over_Skr": SPRING,
    "Wrf_over_Skr": SPRING,
    "Sp_in": STROKE,
    "PD_bpd": f"displacement follows stroke: {STROKE}",
}
KNOWN_MISSES = {
    API: {
        **COMMON_MISSES,
        "Sp_in": TAPER_STROKE,
        "PD_bpd": f"displacement follows stroke: {TAPER_STROKE}",
    },
    TAKACS: {
        **COMMON_MISSES,
        "kr_lb_per_in": SPRING,
        "Sp_in": TAPER_STROKE,
        "PD_bpd": f"{TAPER_STROKE}; Takacs also uses the 0.116 displacement coefficient",
    },
    GIPSON: {
        **COMMON_MISSES,
        "Sp_in": GIPSON_STROKE,
        "PD_bpd": f"displacement follows stroke: {GIPSON_STROKE}",
    },
}

# References computed from other printed values rather than printed themselves.
DERIVED = {
    TAKACS: {"Er_in_per_lb_ft", "Skr_lb"},  # 6.155e-3 / 5000 and 120 x 162.5
    GIPSON: {"Wrf_over_Skr"},               # 14,055 / 20,928
}


def run_case(case):
    inputs = case["inputs"]
    factors = inputs["table_factors"]
    diameters = {rod["diameter_in"] for rod in inputs["rod_taper"]}
    return analyse(
        rod_length_ft=inputs["pump_depth_ft"],
        rod_diameter_in=max(diameters),
        surface_stroke_in=inputs["stroke_in"],
        strokes_per_minute=inputs["spm"],
        plunger_diameter_in=inputs["plunger_diameter_in"],
        fluid_level_ft=inputs["fluid_level_ft"],
        specific_gravity=inputs["fluid_sg"],
        taper_factor=factors["Fc"],
        is_tapered=len(diameters) > 1,
        unit_geometry=inputs["unit_geometry"],
        rod_weight_lb_per_ft=factors["Wr_lb_per_ft"],
    )


def references(case):
    expected = case["expected"]
    if case["case_id"] == TAKACS:
        values = expected["example_3_5_rp11l"].copy()
        # Same well and static loads. Only 3-5 supplies the design outputs.
        static = expected["example_3_1_approximate"]
        values.update(Fo_lb=static["Fo_lb"], W_lb=static["Wr_lb"])
        values.update(case["tolerance_basis"])
    else:
        values = {**expected["intermediate"], **expected["outputs"]}
    if case["case_id"] == API:
        values.update(case["chart_read_reference"])
    if case["case_id"] == GIPSON:
        # Exhibit 3 prints both loads but does not tabulate their ratio.
        values["Wrf_over_Skr"] = values["Wrf_lb"] / values["Skr_lb"]
    values["Er_in_per_lb_ft"] = case["inputs"]["table_factors"]["Er_in_per_lb_ft"]
    return values


def measurements(case, result):
    rod = result.rod_string
    return {
        "Fo_lb": rod.fluid_load_lb,
        "W_lb": rod.weight_in_air_lb,
        "Wrf_lb": rod.buoyant_weight_lb,
        "N_over_No": case["inputs"]["spm"] / result.natural_frequency_spm,
        "N_over_No_prime": result.speed_ratio,
        "inv_kr_in_per_lb": 1 / rod.spring_rate_lb_per_in,
        "Skr_lb": rod.stroke_spring_product_lb,
        "Fo_over_Skr": rod.fo_over_skr,
        "Wrf_over_Skr": rod.wrf_over_skr,
        "Sp_in": result.plunger_stroke_in,
        "PD_bpd": result.pump_displacement_bpd,
        "Er_in_per_lb_ft": rod.elastic_constant,
        "No_spm": result.natural_frequency_spm,
        "No_prime_spm": result.taper_adjusted_frequency_spm,
        "kr_lb_per_in": rod.spring_rate_lb_per_in,
    }


# Dimensionless ratios are printed to a fixed number of decimals: three in
# the Reddy table and Exhibit 3, two in Takacs Example 3-5 (the report notes
# its factors are read to only two decimals), four for the Gipson Fo/Skr. The
# printed value carries no more precision, so the comparison allows one unit
# in the last printed digit, which covers rounding and truncation. Derived
# references (DERIVED) are not printed and get no allowance.
PRINTED_DECIMALS = {
    API: {"N_over_No": 3, "N_over_No_prime": 3, "Fo_over_Skr": 3, "Wrf_over_Skr": 3},
    TAKACS: {"N_over_No": 2, "N_over_No_prime": 2, "Fo_over_Skr": 2, "Wrf_over_Skr": 2},
    GIPSON: {"N_over_No": 3, "N_over_No_prime": 3, "Fo_over_Skr": 4},
}


def printed_precision(case, quantity):
    decimals = PRINTED_DECIMALS[case["case_id"]].get(quantity)
    return 0.0 if decimals is None else 10.0 ** -decimals


def relative_tolerance(case, quantity):
    tolerances = case["tolerances"]
    if quantity == "PD_bpd":
        # Takacs and Gipson give only the Sp band. At fixed bore and speed,
        # PD is proportional to Sp, so the relative stroke band propagates.
        bands = tolerances["tier_b_rel"]
        return bands.get("PD_bpd", bands["Sp_in"])
    if quantity == "Sp_in":
        return tolerances["tier_b_rel"][quantity]
    return tolerances["tier_a_rel"]


def numeric_cases():
    common = (
        "Fo_lb", "W_lb", "Wrf_lb", "N_over_No", "N_over_No_prime",
        "inv_kr_in_per_lb", "Skr_lb", "Fo_over_Skr", "Wrf_over_Skr",
        "Sp_in", "PD_bpd", "Er_in_per_lb_ft",
    )
    for case in CASES:
        extra = ("No_spm", "No_prime_spm", "kr_lb_per_in") if case["case_id"] == TAKACS else ()
        for quantity in common + extra:
            yield pytest.param(case, quantity, id=f"{case['case_id']}-{quantity}")


@pytest.mark.parametrize("case,quantity", numeric_cases())
def test_rp11l_quantity(case, quantity, request):
    published = references(case)[quantity]
    actual = measurements(case, run_case(case))[quantity]
    rel = relative_tolerance(case, quantity)
    cause = KNOWN_MISSES[case["case_id"]].get(quantity)
    if cause:
        error = 100 * (actual - published) / published
        label = "derived" if quantity in DERIVED.get(case["case_id"], ()) else "published"
        reason = (
            f"{label}={published:.9g}, analyse()={actual:.9g}, "
            f"error={error:+.4f}%: {cause}"
        )
        request.applymarker(pytest.mark.xfail(strict=True, raises=AssertionError, reason=reason))
    assert actual == pytest.approx(published, rel=rel, abs=printed_precision(case, quantity))


@pytest.mark.xfail(strict=True, raises=AssertionError, reason=(
    "published N/No' = 0.321 (Basya 2021, Tabel 2.3, item 10) cannot be "
    "reproduced from the same table's N/No = 0.326 and Fc = 1.082, which give "
    "0.301; the derived 0.302 is checked separately"
))
def test_api_published_speed_ratio_conflict():
    case = next(case for case in CASES if case["case_id"] == API)
    published = case["expected"]["intermediate"]["N_over_No_prime"]
    actual = run_case(case).speed_ratio
    assert actual == pytest.approx(published, abs=printed_precision(case, "N_over_No_prime"))


@pytest.mark.parametrize("case", CASES, ids=lambda case: case["case_id"])
def test_rp11l_chart_outputs(case, request):
    values = references(case)
    result = run_case(case)
    actual = {key: getattr(result, key.lower(), None) for key in CHART_OUTPUTS}
    totals = ", ".join(f"{key.split('_')[0]}={values[key]}" for key in CHART_OUTPUTS)
    comparisons = []
    for key, value in actual.items():
        if value is None:
            comparisons.append(f"{key}: absent, error=n/a")
        else:
            error = 100 * (value - values[key]) / values[key]
            comparisons.append(f"{key}: {value:g}, error={error:+.4f}%")
    reason = (
        "not implemented: API RP 11L chart factors F1/Skr, F2/Skr, 2T/S2kr, "
        f"F3/Skr absent from the rod_pump path; published {totals}; "
        f"analyse(): {', '.join(comparisons)}"
    )
    request.applymarker(pytest.mark.xfail(strict=True, raises=AssertionError, reason=reason))
    missing = [key for key, value in actual.items() if value is None]
    assert not missing, f"Missing RP 11L design outputs: {missing}"
    for key, value in actual.items():
        assert value == pytest.approx(values[key], rel=chart_output_tolerance(case, key)), key


def chart_output_tolerance(case, key):
    """Chart-read outputs carry the Tier B band; CBE is chart-independent (Tier A)."""
    if key == "CBE_lb":
        return case["tolerances"]["tier_a_rel"]
    return case["tolerances"]["tier_b_rel"][key]


def test_chart_output_tolerance_bands():
    for case in CASES:
        tolerances = case["tolerances"]
        assert chart_output_tolerance(case, "CBE_lb") == tolerances["tier_a_rel"]
        for key in ("PPRL_lb", "MPRL_lb", "PT_in_lb", "PRHP_hp"):
            assert chart_output_tolerance(case, key) == tolerances["tier_b_rel"][key]
