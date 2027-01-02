"""Published conventional-unit API RP 11L examples from rsrod3-desk/REPORT.md.

Section 3, cases 1 to 3. Source SHA-256 prefix 8473929399353235.

The public path takes the published net lift, Fc, mean weight and effective
compliance. Checks of Er therefore verify input propagation only.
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
# The empty API and Takacs entries rest on inputs pinned by the provenance
# tests at the end of this file; their match to the originals is assumed.
STROKE = "static rod stretch without chart stroke or tubing stretch"
KNOWN_MISSES = {
    API: {},
    TAKACS: {},
    GIPSON: {"Sp_in": STROKE, "PD_bpd": f"displacement follows stroke: {STROKE}"},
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
        fluid_level_ft=None,
        net_lift_ft=inputs["fluid_level_ft"],
        taper_compliance_in_per_lb_ft=factors["Er_in_per_lb_ft"],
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


# Input provenance, checked without analyse(). The API case inputs are not
# printed by Basya (2021) Tabel 2.3; each is recovered here from that table's
# printed factors with the RP 11L form relations (Fo = 0.340 G D^2 H,
# 1/kr = Er L, Skr = S kr, No = 245000 / L, Wrf = W (1 - 0.128 G),
# PD = 0.1166 Sp N D^2, Sp = (Sp/S) S - Fo/kt). The Takacs inputs are then checked the other way:
# they must reproduce every printed intermediate of Examples 3-1 and 3-5 at
# its printed digits. A wrong transcribed input breaks at least one relation.
# Assumed: the copies read match the published originals (RP 11L Form 11L-1,
# Takacs Chapter 3); no official copy of either was available.
def test_api_inputs_recovered_from_printed_table():
    case = next(case for case in CASES if case["case_id"] == API)
    inputs, factors = case["inputs"], case["inputs"]["table_factors"]
    printed = {**case["expected"]["intermediate"], **case["expected"]["outputs"]}
    depth = printed["inv_kr_in_per_lb"] / factors["Er_in_per_lb_ft"]
    gravity = (1 - printed["Wrf_lb"] / printed["W_lb"]) / 0.128
    plunger_area = printed["PD_bpd"] / (0.1166 * printed["Sp_in"] * inputs["spm"])
    recovered = {
        "pump_depth_ft": depth,
        "stroke_in": printed["Skr_lb"] * printed["inv_kr_in_per_lb"],
        "spm": printed["N_over_No"] * 245000 / depth,
        "fluid_sg": gravity,
        "fluid_level_ft": printed["Fo_lb"] / (0.340 * inputs["fluid_sg"] * inputs["plunger_diameter_in"] ** 2),
        "plunger_diameter_in": plunger_area ** 0.5,
    }
    # Each bound is one unit in the last printed digit of the value used.
    bounds = {"pump_depth_ft": 1, "stroke_in": 0.01, "spm": 0.05,
              "fluid_sg": 0.005, "fluid_level_ft": 1, "plunger_diameter_in": 0.005}
    for name, value in recovered.items():
        assert value == pytest.approx(inputs[name], abs=bounds[name]), name
    assert printed["W_lb"] == pytest.approx(factors["Wr_lb_per_ft"] * depth, abs=1)
    assert factors["Et_in_per_lb_ft"] * depth == pytest.approx(printed["inv_kt_in_per_lb"], abs=0.001e-3)
    net = printed["Sp_over_S"] * printed["Skr_lb"] * printed["inv_kr_in_per_lb"] - printed["Fo_lb"] * printed["inv_kt_in_per_lb"]
    assert net == pytest.approx(printed["Sp_in"], abs=0.05)


def test_takacs_inputs_reproduce_printed_intermediates():
    case = next(case for case in CASES if case["case_id"] == TAKACS)
    inputs, factors = case["inputs"], case["inputs"]["table_factors"]
    static = case["expected"]["example_3_1_approximate"]
    printed = case["expected"]["example_3_5_rp11l"]
    depth, stroke, spm = inputs["pump_depth_ft"], inputs["stroke_in"], inputs["spm"]
    gravity, area = inputs["fluid_sg"], inputs["plunger_diameter_in"] ** 2
    weight = factors["Wr_lb_per_ft"] * depth
    compliance = printed["inv_kr_in_per_lb"]
    skr = stroke / compliance
    natural = 245000 / depth
    fluid = 0.340 * gravity * area * inputs["fluid_level_ft"]
    assert sum(rod["fraction"] for rod in inputs["rod_taper"]) == pytest.approx(1)
    assert weight == pytest.approx(static["Wr_lb"], abs=1)
    assert fluid == pytest.approx(static["Fo_lb"], abs=2)  # printed 3487, 1 lb rounding
    assert weight * (1 - 0.128 * gravity) == pytest.approx(printed["Wrf_lb"], abs=1)
    assert 1 / compliance == pytest.approx(printed["kr_lb_per_in"], abs=0.1)
    assert natural == pytest.approx(printed["No_spm"], abs=0.5)
    assert natural * factors["Fc"] == pytest.approx(printed["No_prime_spm"], abs=0.05)
    assert spm / natural == pytest.approx(printed["N_over_No"], abs=0.01)
    assert spm / (natural * factors["Fc"]) == pytest.approx(printed["N_over_No_prime"], abs=0.01)
    assert static["Fo_lb"] / skr == pytest.approx(printed["Fo_over_Skr"], abs=0.01)
    assert printed["Wrf_lb"] / skr == pytest.approx(printed["Wrf_over_Skr"], abs=0.01)
    tubing = factors["Et_in_per_lb_ft"] * depth
    net = printed["Sp_over_S"] * stroke - static["Fo_lb"] * tubing
    assert net == pytest.approx(printed["Sp_in"], abs=0.05)
    assert 0.116 * printed["Sp_in"] * spm * area == pytest.approx(printed["PD_bpd"], abs=0.05)
