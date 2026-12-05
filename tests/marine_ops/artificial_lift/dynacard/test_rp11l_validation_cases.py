"""Published conventional-unit API RP 11L examples from rsrod3-desk/REPORT.md.

Section 3, cases 1 to 3. Source SHA-256 prefix 8473929399353235.

analyse() takes the tapered string through rod_sections (series Er from the
section lengths) or a tabulated string Er with the string weight. Takacs
passes its sections; API and Gipson pass their printed Table 4.1 Er.
Published net stroke uses chart stroke less tubing stretch (Fo / kt). The path
has no chart Sp/S and no tubing-stretch term. It subtracts rod stretch from
surface stroke and leaves overtravel at its default because the RP 11L
examples do not supply it.
"""

from pathlib import Path

import pytest
import yaml

from digitalmodel.marine_ops.artificial_lift.dynacard.rod_pump.analysis import analyse
from digitalmodel.marine_ops.artificial_lift.dynacard.rod_pump.rp11l_outputs import (
    ChartFactors,
    torque_adjustment_from_percent,
)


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
TAKACS_SPRING = (
    "published taper with the module steel modulus (E = 3.1e7 psi) gives a "
    "lower Er than Example 3-5; the same residual of about -0.75 % appears "
    "between a Wr-weighted Er and the Table 4.1 Er for API 76 (modulus or area "
    "basis, not established)"
)
STROKE = "static plunger stroke omits chart overtravel and tubing stretch"
GIPSON_STROKE = (
    f"{STROKE}; with the tabulated Er the stroke-method gap is no longer offset "
    "by a stiff spring rate (S - Fo/kr = 80.86 in against 108.5 in, about -25 %)"
)
# API and Takacs Sp and PD fall inside their Tier B bands with static rod
# stretch alone. The RP 11L method (chart Sp/S and tubing stretch) is still
# absent: the stroke-method gap and the tapered spring rate offset each other,
# so these passes do not validate the stroke method. The Gipson miss, where
# the offset does not occur, shows the gap.
KNOWN_MISSES = {
    API: {},
    TAKACS: {
        quantity: TAKACS_SPRING for quantity in (
            "Er_in_per_lb_ft", "inv_kr_in_per_lb", "kr_lb_per_in", "Skr_lb",
        )
    },
    GIPSON: {"Sp_in": GIPSON_STROKE, "PD_bpd": f"displacement follows stroke: {GIPSON_STROKE}"},
}

# API and Gipson pass the printed Table 4.1 Er into analyse(), so the Er
# comparison only confirms the input reaches the result. It is an input check,
# not a validation of the elastic constant. Takacs computes Er from sections.
INPUT_CHECKS = {API: {"Er_in_per_lb_ft"}, GIPSON: {"Er_in_per_lb_ft"}}

# References computed from other printed values rather than printed themselves.
DERIVED = {
    TAKACS: {"Er_in_per_lb_ft", "Skr_lb"},  # 6.155e-3 / 5000 and 120 x 162.5
    GIPSON: {"Wrf_over_Skr"},               # 14,055 / 20,928
}

def run_case(case):
    inputs = case["inputs"]
    factors = inputs["table_factors"]
    taper = inputs["rod_taper"]
    length = inputs["pump_depth_ft"]
    if case["case_id"] == TAKACS:
        stiffness = {"rod_sections": [(r["diameter_in"], r["fraction"] * length) for r in taper]}
    else:
        stiffness = {"rod_elastic_constant_in_per_lb_ft": factors["Er_in_per_lb_ft"]}
    return analyse(
        rod_length_ft=length,
        rod_diameter_in=taper[0]["diameter_in"],
        surface_stroke_in=inputs["stroke_in"],
        strokes_per_minute=inputs["spm"],
        plunger_diameter_in=inputs["plunger_diameter_in"],
        fluid_level_ft=inputs["fluid_level_ft"],
        specific_gravity=inputs["fluid_sg"],
        taper_factor=factors["Fc"],
        unit_geometry=inputs["unit_geometry"],
        rod_weight_lb_per_ft=factors["Wr_lb_per_ft"],
        chart_factors=tabulated_chart_factors(case),
        **stiffness,
    )


def tabulated_chart_factors(case):
    """Chart readings as tabulated by the source, or None.

    API: every reading is printed in Basya (2021) Tabel 2.3. Takacs: Example 3-5
    prints the four load factors and states Ta as 4 % per 0.1 of Wrf/Skr; the
    multiplier is taken about the RP 11L 0.3 reference, Ta = 0.996. Gipson:
    F2/Skr, 2T/S2kr and Ta are unreadable in the Exhibit 3 OCR and only derived
    from the outputs, so no readings are supplied.
    """
    if case["case_id"] == API:
        i = case["expected"]["intermediate"]
        return ChartFactors(i["F1_over_Skr"], i["F2_over_Skr"], i["two_T_over_S2kr"],
                            i["F3_over_Skr"], ta=i["Ta"])
    if case["case_id"] == TAKACS:
        e = case["expected"]["example_3_5_rp11l"]
        ta = torque_adjustment_from_percent(e["Ta_percent_per_0p1"], e["Wrf_over_Skr"])
        return ChartFactors(e["F1_over_Skr"], e["F2_over_Skr"], e["two_T_over_S2kr"],
                            e["F3_over_Skr"], ta=ta)
    return None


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
            suffix = "-input-check" if quantity in INPUT_CHECKS.get(case["case_id"], ()) else ""
            yield pytest.param(case, quantity, id=f"{case['case_id']}-{quantity}{suffix}")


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


TAKACS_SKR_RESIDUAL = (
    "carries the +0.78 % Skr residual of the computed taper Er (19,649 lb "
    "against the derived 19,496 lb)"
)

CHART_OUTPUT_MISSES = {
    TAKACS: f"Tier A band 0.1 %: {TAKACS_SKR_RESIDUAL}",
    GIPSON: "no chart readings supplied: F2/Skr, 2T/S2kr and Ta are unreadable in the Exhibit 3 OCR",
}


@pytest.mark.parametrize("case", CASES, ids=lambda case: case["case_id"])
def test_rp11l_chart_outputs(case, request):
    values = references(case)
    result = run_case(case)
    actual = {key: getattr(result, key.lower(), None) for key in CHART_OUTPUTS}
    cause = CHART_OUTPUT_MISSES.get(case["case_id"])
    if cause:
        totals = ", ".join(f"{key.split('_')[0]}={values[key]}" for key in CHART_OUTPUTS)
        comparisons = []
        for key, value in actual.items():
            if value is None:
                comparisons.append(f"{key}: absent, error=n/a")
            else:
                error = 100 * (value - values[key]) / values[key]
                comparisons.append(f"{key}: {value:g}, error={error:+.4f}%")
        reason = f"{cause}; published {totals}; analyse(): {', '.join(comparisons)}"
        request.applymarker(pytest.mark.xfail(strict=True, raises=AssertionError, reason=reason))
    missing = [key for key, value in actual.items() if value is None]
    assert not missing, f"Missing RP 11L design outputs: {missing}"
    assert result.chart_factor_basis == "caller-supplied"
    for key, value in actual.items():
        assert value == pytest.approx(values[key], rel=chart_output_tolerance(case, key)), key


# Band from the source of the chart factors. Tier A when every factor is
# printed: API (all five in Basya 2021, Tabel 2.3) and Takacs (four in Example
# 3-5, Ta from its printed 4 % per 0.1 of Wrf/Skr). Tier B when any factor is
# chart-read: Gipson (F2/Skr, 2T/S2kr and Ta unreadable in the Exhibit 3 OCR).
PRINTED_FACTOR_CASES = {API, TAKACS}


def chart_output_tolerance(case, key):
    """Tier A for printed factors, Tier B for chart reads; CBE is chart-independent."""
    if key == "CBE_lb" or case["case_id"] in PRINTED_FACTOR_CASES:
        return case["tolerances"]["tier_a_rel"]
    return case["tolerances"]["tier_b_rel"][key]


def test_chart_output_tolerance_bands():
    # API and Takacs: printed factors, Tier A. Gipson: factors not printed, Tier B.
    for case in CASES:
        tolerances = case["tolerances"]
        assert chart_output_tolerance(case, "CBE_lb") == tolerances["tier_a_rel"]
        for key in ("PPRL_lb", "MPRL_lb", "PT_in_lb", "PRHP_hp"):
            expected = (tolerances["tier_b_rel"][key] if case["case_id"] == GIPSON
                        else tolerances["tier_a_rel"])
            assert chart_output_tolerance(case, key) == expected, (case["case_id"], key)


def test_takacs_ta_from_stated_percent():
    # 4 % per 0.1 of Wrf/Skr about 0.3: Ta = 1 + 0.04 x (0.29 - 0.3) / 0.1.
    case = next(case for case in CASES if case["case_id"] == TAKACS)
    assert tabulated_chart_factors(case).ta == pytest.approx(0.996)
    # PT = 2T/S2kr x Skr x S/2 x Ta = 0.245 x 19,648.898 x 60 x 0.996. Ignoring
    # Ta gives 288,838.80 (+0.40 %), outside the 1e-6 band.
    assert run_case(case).pt_in_lb == pytest.approx(287_683.45, rel=1e-6)


def test_chart_outputs_absent_without_factors():
    case = next(case for case in CASES if case["case_id"] == GIPSON)
    result = run_case(case)
    assert result.chart_factor_basis == "not supplied"
    assert all(getattr(result, key.lower()) is None for key in CHART_OUTPUTS)


@pytest.mark.parametrize("key", [
    pytest.param("PPRL_lb", marks=pytest.mark.xfail(strict=True, raises=AssertionError,
                 reason=f"published 11,840, ours 11,887.4, +0.40 %: {TAKACS_SKR_RESIDUAL}")),
    pytest.param("MPRL_lb", marks=pytest.mark.xfail(strict=True, raises=AssertionError,
                 reason=f"published 3,455, ours 3,438.4, -0.48 %: {TAKACS_SKR_RESIDUAL}")),
    pytest.param("PT_in_lb", marks=pytest.mark.xfail(strict=True, raises=AssertionError,
                 reason=f"published 285,503, ours 287,683, +0.76 %: {TAKACS_SKR_RESIDUAL}")),
    pytest.param("PRHP_hp", marks=pytest.mark.xfail(strict=True, raises=AssertionError,
                 reason=f"published 11.8, ours 11.91, +0.92 %: {TAKACS_SKR_RESIDUAL}")),
    "CBE_lb",
])
def test_takacs_determined_chart_outputs(key):
    # Ta from the stated 4 % per 0.1 of Wrf/Skr; all five outputs are checked.
    case = next(case for case in CASES if case["case_id"] == TAKACS)
    result = run_case(case)
    published = case["expected"]["example_3_5_rp11l"][key]
    allowance = 0.1 if key == "PRHP_hp" else 0.0  # printed to one decimal
    assert getattr(result, key.lower()) == pytest.approx(
        published, rel=case["tolerances"]["tier_a_rel"], abs=allowance)
