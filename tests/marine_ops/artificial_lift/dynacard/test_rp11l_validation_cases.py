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
SPRING = "single top diameter determines spring rate instead of the tapered Er"
STROKE = "static rod stretch at top diameter, without chart stroke or tubing stretch"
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
    API: COMMON_MISSES,
    TAKACS: {
        **COMMON_MISSES,
        "kr_lb_per_in": SPRING,
        "PD_bpd": f"{STROKE}; Takacs also uses the 0.116 displacement coefficient",
    },
    GIPSON: COMMON_MISSES,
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


# Speed ratios are printed to a fixed number of decimals: three in the RP 11L
# form table and Exhibit 3, two in Takacs Example 3-5 (the report notes its
# factors are read to only two decimals). The printed value carries no more
# precision, so the comparison allows one unit in the last printed digit,
# which covers both rounding and truncation of the printed figure.
SPEED_RATIO_DECIMALS = {API: 3, TAKACS: 2, GIPSON: 3}


def printed_precision(case, quantity):
    if quantity in ("N_over_No", "N_over_No_prime"):
        return 10.0 ** -SPEED_RATIO_DECIMALS[case["case_id"]]
    return 0.0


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
        reason = (
            f"published={published:.9g}, analyse()={actual:.9g}, "
            f"error={error:+.4f}%: {cause}"
        )
        request.applymarker(pytest.mark.xfail(strict=True, raises=AssertionError, reason=reason))
    assert actual == pytest.approx(published, rel=rel, abs=printed_precision(case, quantity))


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
