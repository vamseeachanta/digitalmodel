"""Regression cases for fatigue decisions, using synthetic loads and analytic lives."""

import inspect
import math

import numpy as np
import pandas as pd
import pytest

from digitalmodel.fatigue import (
    counting_contract as contract,
    crack_growth as growth,
    environmental_correction as env,
    fatg,
    fatlas_benchmark as atlas,
    fatlas_growth_multiaxial as combined,
    hotspot_stress as toe,
    orcaflex_fatigue as direct,
    orcaflex_fatigue_batch as batch,
    rainflow,
    scf_library as scf,
    sn_curve_algebra as algebra,
    sn_library as library,
    sn_library_api as api,
)
from digitalmodel.fatigue.fatigue_margin import rainflow_miner_damage
from digitalmodel.fatigue.multiaxial_fatigue import multiaxial_damage_interaction
from digitalmodel.fatigue.pipe_weld_scf import scf_conical_transition, weld_profiling_factors
from digitalmodel.fatigue.sn_curves import get_sn_curve


def test_threshold_only_at_critical_depth():
    # Integral of 1/(C * (5.06 - 100a)^3).
    life, history = growth.paris_law_life(
        1e-12, 3, lambda a: 5 + 100 * (0.0006 - a), 0.0001, 0.0006, threshold=5
    )
    assert life == pytest.approx((5**-2 - 5.05**-2) / 2e-10)
    assert history.crack_size.iloc[-1] == 0.0006


def test_paris_fourth_power_large_depth_ratio():
    life, _ = growth.paris_law_life(
        1e-12, 4, lambda a: growth.stress_intensity_factor(100, a), 0.0001, 0.1
    )
    assert life == pytest.approx(9990 / (1e-12 * 112**4 * math.pi**2), rel=1e-5)


@pytest.mark.parametrize("factor", [0.5, True, np.inf])
def test_inspection_cannot_exceed_detectable_life(factor):
    with pytest.raises((TypeError, ValueError)):
        growth.inspection_interval(1e-12, 3, 100, 0.001, 0.005, 0.002, safety_factor=factor)


@pytest.mark.parametrize("dk", [False, True])
def test_boolean_intensity(dk):
    with pytest.raises(ValueError):
        growth.paris_law_life(1e-12, 3, dk, 0.001, 0.005, 0.004)


@pytest.mark.parametrize("field", ["ranges", "counts", "signal"])
def test_nonfinite_cycle_evidence(field):
    row = contract.CycleCount([100], [1], [50])
    signal = np.array([0.0, 100, 0])
    if field == "signal":
        signal[1] = np.inf
    else:
        getattr(row, field)[0] = np.nan
        with pytest.raises(ValueError):
            contract.check_exact_distribution(row, [(100, 50, 1)])
    with pytest.raises(ValueError):
        contract.check_counting_contract(row, signal, contract.ResidualPolicy.RETAIN)


def test_retain_requires_span_and_one_cycle():
    assert len(contract.check_counting_contract(contract.CycleCount([], []), [0, 100, 0], "retain")) == 2


def test_integer_rao_squared_in_floating_point():
    result = fatg.fatg_annual_damage(
        [0.5, 1.0], np.array([1000, 1000], dtype=np.int16), [fatg.FatgSeaState(2, 8, 1)]
    )
    # Integer frequency ordinates also require floating-point negative powers.
    grid = np.array([1, 2], dtype=np.int16)
    assert fatg.fatg_significant_stress_range(grid, [1000, 1000], 2, 8) == pytest.approx(
        fatg.fatg_significant_stress_range([1.0, 2.0], [1000, 1000], 2, 8)
    )
    # Two-point trapezoid, response variance 1e6 * 0.249581248.
    assert result.annual_damage == pytest.approx(0.00597641, rel=2e-6)


@pytest.mark.parametrize("factors", [(), (1, 1), (1, 1, 1, 1), (1, np.nan, 1), (1, True, 1)])
def test_three_heading_factors(factors):
    with pytest.raises((TypeError, ValueError)):
        fatg.fatg_sea_state_damage(53, 10, 1, 12, direction_factors=factors)
    assert fatg.fatg_sea_state_damage(53, 10, 1, 12, direction_factors=(1, 1, 1)) == pytest.approx(1.070718)


def test_duration_is_not_a_flag():
    with pytest.raises((TypeError, ValueError)):
        fatg.fatg_heading_cycles(8, 1, seconds_per_year=True)
    assert fatg.fatg_heading_cycles(8, 1) == (1314000,) * 3


@pytest.mark.parametrize("history", ["100", [0, True, 0], [0, "100", 0]])
def test_samples_are_measurements(history):
    with pytest.raises((TypeError, ValueError)):
        rainflow_miner_damage(history, 3, 1000, "none")


def test_splash_penalty_in_returned_curve():
    inp = env.EnvironmentInput(environment="seawater_cp", zone="splash")
    result = env.apply_environment_to_sn(12.164, 3, None, inp)
    assert 10 ** result["log_a"] / 100**3 == pytest.approx(0.7 * 10**11.764 / 1e6)


def test_protection_requires_potential():
    with pytest.raises(ValueError):
        env.environment_correction(env.EnvironmentInput(environment="seawater_cp", cp_potential=np.nan))


@pytest.mark.parametrize("intercept,limit", [(np.inf, None), (12.164, -1), (12.164, np.nan)])
def test_environment_curve_parameters(intercept, limit):
    with pytest.raises(ValueError):
        env.apply_environment_to_sn(intercept, 3, limit, env.EnvironmentInput())


def chain_rows():
    stress = np.array([50.0, 70, 90, 110, 140])
    cycles = 6e10 / stress**3 * [0.5, 2, 1, 2, 0.5]
    return pd.DataFrame(dict(stress_range_MPa=stress, N=cycles, source_id=1, runout=0.0))


def test_two_bar_area_divides_chain_margin_by_eight():
    rows = chain_rows()
    key = "life_factor_mean_vs_studless"
    assert atlas.chain_group_result("all", rows)[key] == 1
    rows["stress_range_MPa"] /= 2
    assert atlas.chain_group_result("all", rows)[key] == 0.125
    assert "upper bound" in atlas.__doc__


@pytest.mark.parametrize("flag", [np.nan, 2, -1])
def test_failure_status_is_binary(flag):
    rows = chain_rows()
    rows.loc[4, "runout"] = flag
    with pytest.raises(ValueError, match="runout"):
        atlas.chain_group_result("all", rows)
    with pytest.raises(ValueError, match="runout"):
        atlas.fit_sn(rows.stress_range_MPa, rows.N, rows.runout, slope=3)


def test_insufficient_reference_family():
    rows = pd.DataFrame(dict(
        dataset="HCY-multiaxial-welded", secondary_load="torsion", N=10000,
        specimen_type="example", runout=0, load_case=["primary only"] * 4 + ["proportional"],
    ))
    assert combined.multiaxial_results(rows) == []


def test_quadratic_requires_thickness():
    with pytest.raises(ValueError):
        toe.extrapolate_hotspot_quadratic(0, 120, 100, 90)


def test_derivatives_at_toe():
    assert toe.extrapolate_hotspot_linear(10, 120, 90).gradient == -5
    # sigma(x) = 200 - 16x + 0.5x²
    assert toe.extrapolate_hotspot_quadratic(10, 144, 96.5, 74).gradient == -16


def test_iiw_fine_mesh_three_point_readout():
    assert toe.recommended_readout_distances(10, "fine_mesh") == [4, 9, 14]


def test_display_bins_do_not_change_miner_sum():
    expected = (2500 * 200**3 + 20**3) / 10**11.687
    for bins in (1, 20):
        result = rainflow.fatigue_life([0, 200] * 2500 + [0, 20, 0], "D", "free_corrosion", n_bins=bins)
        assert result["damage"] == pytest.approx(expected)
        assert result["pass_fail"] == "FAIL"


@pytest.mark.parametrize("bins", [0, True, -1, 1.5])
def test_display_bins_are_positive_integers(bins):
    with pytest.raises(ValueError, match="n_bins"):
        rainflow.fatigue_life([0, 200, 0], "D", n_bins=bins)


def test_no_evidence_is_not_zero_damage():
    with pytest.raises(ValueError):
        rainflow.fatigue_life([], "D")


@pytest.mark.parametrize("samples", [
    np.ma.array([0, 0, 0], mask=[False, True, False]), [0, 200j, 0], [0, True, 0],
])
def test_invalid_stress_samples(samples):
    histories = {"A": direct.StressHistory(samples, "MPa")}
    state = batch.SeaState("sea", 1, batch.StressRecord(20, histories))
    curve = get_sn_curve("D")
    with pytest.raises(ValueError):
        batch.batch_fatigue([state], curve, curve_description="D", design_life_years=25,
                            design_fatigue_factor=1)
    with pytest.raises(ValueError):
        direct.fatigue_assessment(histories, curve, 25, exposure_duration=1, time_unit="h",
                                  curve_basis=direct.CurveBasis("D", "MPa"))
    with pytest.raises(ValueError):
        rainflow.fatigue_life(samples, "D")


def test_extra_csv_column(tmp_path):
    path = tmp_path / "history.csv"
    path.write_text("time_s,A\n0,0,0\n10,0,200\n20,0,0\n")
    with pytest.raises(ValueError):
        batch.load_stress_histories_csv(path)


def test_miner_is_linear():
    assert multiaxial_damage_interaction(0.6, 0.6) == 1.2
    assert multiaxial_damage_interaction(0.6, 0.6, exponent=2) == 0.72


@pytest.mark.parametrize("angle", [90, 120, 135])
def test_tangent_domain(angle):
    with pytest.raises(ValueError):
        scf_conical_transition(500, 20, 20, angle)
    with pytest.raises(ValueError):
        weld_profiling_factors(20, 20, angle)


def test_decimal_long_chord_boundary():
    joint = scf.TubularJointGeometry(D=273.1, T=5, d=219.1, t=4, L=1638.6)
    assert scf.efthymiou_ty_axial(joint).governing == 18.609
    assert scf.efthymiou_ty_opb(joint).governing == 20.294


@pytest.mark.parametrize("theta,wall", [(0, 40), (45, 0)])
def test_gap_joint_validity(theta, wall):
    joint = scf.TubularJointGeometry(D=1000, T=wall, d=500, t=20, L=6000, g=100, theta=theta)
    with pytest.raises(ValueError):
        scf.efthymiou_k_axial(joint)


def test_governing_is_largest_component():
    assert scf.SCFResult(scf_chord=5.2, scf_brace=3.2, governing=1).governing == 5.2


@pytest.mark.parametrize("field", ["scf_chord", "scf_brace"])
@pytest.mark.parametrize(
    "value",
    [float("nan"), math.inf, None, True, np.bool_(True), 0, -1.0, 1 + 0j,
     np.timedelta64(2, "s"), np.ma.masked, "2.0"],
)
def test_governing_needs_both_valid_components(field, value):
    # Review r8 point 1: max(2.249, nan) is 2.249 but max(1.838, nan) is 1.838,
    # so a missing brace factor could replace the governing 2.249 by 1.838.
    row = scf.efthymiou_ty_ipb(scf.TubularJointGeometry(D=1000, T=50, d=500, t=25)).model_dump()
    assert row["governing"] == max(row["scf_chord"], row["scf_brace"])
    row[field] = value
    with pytest.raises(ValueError):
        scf.SCFResult(**row)
    row.pop("governing")
    with pytest.raises(ValueError):
        scf.SCFResult(**row)


@pytest.mark.parametrize("value", [float("nan"), True, None, -1.0, "2"])
def test_supplied_governing_must_be_a_number(value):
    with pytest.raises(ValueError):
        scf.SCFResult(scf_chord=5.2, scf_brace=3.2, governing=value)


def test_governing_accepts_numpy_integer_components():
    result = scf.SCFResult(scf_chord=np.int32(5), scf_brace=np.float32(3.5))
    assert result.governing == 5.0
    assert type(result.governing) is float


def test_joint_reference_is_the_1988_conference():
    assert "Offshore Tubular Joints" in scf.__doc__
    assert "OTC 4829" not in inspect.getsource(scf)


@pytest.mark.parametrize("value", [True, np.bool_(True), "1"])
def test_scalar_algebra_types(value):
    with pytest.raises((TypeError, ValueError)):
        algebra.segment_cycles(12.164, 3, value)
    with pytest.raises((TypeError, ValueError)):
        algebra.bending_stress_factor(value, 500)


@pytest.mark.parametrize("second", [(15.606, None), (None, 5), (np.nan, 3)])
def test_complete_second_segment(second):
    with pytest.raises(ValueError):
        algebra.two_slope_stress(1e8, 12.164, 3, *second)
    assert algebra.two_slope_stress(1e8, 12.164, 3, 15.606, 5) == pytest.approx(10**(7.606/5))


@pytest.mark.parametrize("name", [None, True, np.nan])
def test_curve_name(name):
    with pytest.raises(ValueError, match="Unknown curve"):
        get_sn_curve(name)


@pytest.mark.parametrize("environment,a", [("air", 1.01e15), ("seawater_cp", 4.04e14)])
def test_abs_b_guide_section_3_tables_1_and_2(environment, a):
    assert library.get_library_curve(f"ABS:B:{environment}").cycles(300) == pytest.approx(a / 300**4)


@pytest.mark.parametrize("cls,a,c", [("E", 4.16e11, 2.30e15), ("F", 2.52e11, 9.97e14)])
def test_abs_protected_branches(cls, a, c):
    # ABS Guide (June 2020), Section 3, Table 2. Check both sides of the knee.
    curve = library.get_library_curve(f"ABS:{cls}:seawater_cp")
    assert curve.cycles([100, 20]) == pytest.approx([a / 100**3, c / 20**5])


def test_abs_unverified_rows_refuse():
    for cls in "ACDG":
        for zone in ("air", "seawater_cp"):
            with pytest.raises(library.UnconfirmedSNCurveError):
                library.get_library_curve(f"ABS:{cls}:{zone}")


def test_discontinuous_iso_cp_curves_are_withdrawn():
    for i in range(1, 9):
        with pytest.raises(library.UnconfirmedSNCurveError, match="4949"):
            library.get_library_curve(f"ISO19902:T{i}:seawater_cp")


def test_bs_e_im_and_choung_table_9():
    curve = library.get_library_curve("BS7608:E:air")
    assert curve.cycles(100) == pytest.approx(10**12.0153 / 100**3)
    assert curve.cycles(20) == pytest.approx(5e7 * ((10**12.0153 / 5e7)**(1/3) / 20)**5)


@pytest.mark.parametrize("field,bad", [("n_transition", np.nan), ("m1", 0), ("log_a2", np.inf)])
def test_invalid_curve_parameters(field, bad):
    record = library.get_library_curve("DNV-RP-C203:D:air").model_dump()
    with pytest.raises(ValueError):
        library.SNCurveRecord(**{**record, field: bad})


@pytest.mark.parametrize("stress", [[100, False], np.ma.array([100, 0], mask=[0, 1]), -100, -np.inf, np.inf])
def test_invalid_stress_ranges(stress):
    with pytest.raises((TypeError, ValueError), match="stress_range"):
        library.get_library_curve("DNV-RP-C203:D:air").cycles(stress)


def test_ec3_category_cutoff_at_100_million():
    for cat in (36, 100, 160):
        name = f"EC3:Cat{cat}:air"
        limit = cat * (2/5)**(1/3) * (5/100)**(1/5)
        stresses = [0.99 * limit, limit, cat]
        expected = [np.inf, 1e8, 2e6]
        assert library.get_library_curve(name).cycles(stresses) == pytest.approx(expected, rel=0.0015)
        assert api.calculate_endurance(api.get_curve(name), stresses) == pytest.approx(expected, rel=0.0015)


def test_aws_locator():
    curve = next(c for c in library.get_catalog().curves if c.curve_id == "AWS-D1.1:D:air")
    assert "Table 4.5" in curve.source
    assert "Table 2.5" not in curve.note


# Switch stress and sources from the first review of #9130.

@pytest.mark.parametrize("cls,env", [("E", "air"), ("F", "seawater_cp")])
@pytest.mark.parametrize("bad", [np.nan, np.inf, 0, -5, True, np.bool_(True), "27", np.timedelta64(30, "s"), 1j])
def test_abs_bilinear_refuses_bad_switch_stress(cls, env, bad):
    record = library.get_library_curve(f"ABS:{cls}:{env}").model_dump()
    with pytest.raises((TypeError, ValueError)):
        library.SNCurveRecord(**{**record, "endurance_limit": bad})
    with pytest.raises((TypeError, ValueError)):
        api.SNCurve(**{**record, "endurance_limit": bad})


@pytest.mark.parametrize("cls,env,expected", [("E", "air", 1.04e6), ("F", "seawater_cp", 2.52e5)])
def test_abs_bilinear_needs_its_switch_stress(cls, env, expected):
    record = library.get_library_curve(f"ABS:{cls}:{env}")
    assert record.cycles(100) == pytest.approx(expected)
    missing = library.SNCurveRecord(**{**record.model_dump(), "endurance_limit": None})
    with pytest.raises(TypeError, match="endurance_limit"):
        missing.cycles(100)
    with pytest.raises(TypeError, match="endurance_limit"):
        api.calculate_endurance(api.SNCurve(**{**record.model_dump(), "endurance_limit": None}), 100)


def test_endurance_limit_accepts_numpy_integer():
    record = library.get_library_curve("ABS:E:air").model_dump()
    rebuilt = library.SNCurveRecord(**{**record, "endurance_limit": np.int32(47)})
    assert rebuilt.endurance_limit == 47.0


@pytest.mark.parametrize("name,log_a", [
    ("PD5500:E:air", 12.02), ("HSE-OTH92:E:air", 12.02), ("DoE1990:E:air", 12.02),
    ("HSE-OTH92:E:free_corrosion", 12.02 - 0.3), ("BS7608:E:air", 12.0153),
])
def test_class_e_coefficients_per_standard(name, log_a):
    # Only BS 7608 Class E carries the Im and Choung (2021) Table 9 value.
    assert library.get_library_curve(name).cycles(100) == pytest.approx(10**log_a / 100**3)


def test_abs_legacy_rows_name_no_table_as_source():
    curves = {c.curve_id: c for c in library.get_catalog().curves}
    for cls in "ACDG":
        for env in ("air", "seawater_cp"):
            c = curves[f"ABS:{cls}:{env}"]
            assert c.source.startswith("Unverified legacy values; not taken from")
            assert c.standard_edition == "unverified (legacy)"
    for name in ("ABS:B:air", "ABS:E:seawater_cp"):
        assert curves[name].source.endswith(("Table 1", "Table 2"))
    assert {c.standard for c in curves.values() if c.curve_id.startswith("ABS:")} == {
        "ABS Offshore Fatigue Guide"}
    assert len(library.search_curves(standard="ABS Steel Vessel Rules")) == 14


def test_ec3_note_cites_clause_7_1():
    note = library.get_library_curve("EC3:Cat36:air").note
    assert "clause 7.1" in note and "Tables 8.1 to 8.10" in note


def test_bs_e_clause_locator_marked_assumed():
    record = library.get_library_curve("BS7608:E:air")
    note = api.get_curve(record.curve_id).note
    for text in (record.source, note):
        assert "locator assumed" in text
        assert "Im and Choung (2021), Table 9" in text


@pytest.mark.parametrize("model", [library.SNCurveRecord, api.SNCurve])
@pytest.mark.parametrize("name,c", [("ABS:E:air", 2.30e15), ("ABS:F:seawater_cp", 9.97e14)])
@pytest.mark.parametrize("field", ["m2", "log_a2"])
def test_abs_second_segment_is_a_pair(model, name, c, field):
    get_curve = library.get_library_curve if model is library.SNCurveRecord else api.get_curve
    data = get_curve(name).model_dump()
    curve = model(**dict(data, m2=np.int32(5)))
    stress = np.int32(20)
    life = (curve.cycles(stress) if model is library.SNCurveRecord
            else api.calculate_endurance(curve, stress))
    assert life == pytest.approx(c / 20**5)
    for missing in (None, np.nan, pd.NA):
        with pytest.raises((ValueError, TypeError), match=field):
            model(**{**data, field: missing})
    data.pop(field)
    with pytest.raises(ValueError, match="m2 and log_a2 must be supplied together"):
        model(**data)
    # Pydantic's model_copy(update=...) bypasses construction checks.
    curve = curve.model_copy(update={field: None})
    with pytest.raises(ValueError, match=field):
        if model is library.SNCurveRecord:
            curve.cycles(20)
        else:
            api.calculate_endurance(curve, 20)


def test_bilinear_knee_count_cannot_be_missing():
    record = library.get_library_curve("BS7608:E:air")
    curve = api.get_curve("BS7608:E:air")
    with pytest.raises((TypeError, ValueError), match="knee"):
        record.model_copy(update={"n_transition": None}).cycles(20)
    with pytest.raises((TypeError, ValueError), match="knee"):
        api.calculate_endurance(curve.model_copy(update={"knee_point": None}), 20)


_BAD_MEASUREMENTS = [
    True, np.bool_(True), np.ma.masked, np.nan, np.inf, np.timedelta64(5, "ns"),
    np.datetime64("2026-01-01"), 1 + 0j, "5", "bad",
]


@pytest.mark.parametrize("model", [library.SNCurveRecord, api.SNCurve])
def test_curve_numbers_checked_before_coercion(model):
    data = library.get_library_curve("ABS:E:air").model_dump()
    knee = "n_transition" if model is library.SNCurveRecord else "knee_point"
    for field in ("m1", "log_a1", "m2", "log_a2", knee, "cutoff_mpa",
                  "endurance_limit", "thickness_ref", "thickness_exponent"):
        for bad in _BAD_MEASUREMENTS:
            with pytest.raises((TypeError, ValueError), match=field):
                model(**{**data, field: bad})


def test_rainflow_numbers_checked_before_coercion():
    data = dict(stress_history=[0, 100, 0], sn_slope_m=3, sn_intercept=1000,
                ultimate_strength_mpa=500)
    for field in data:
        for bad in _BAD_MEASUREMENTS + [None]:
            value = [0, bad, 0] if field == "stress_history" else bad
            with pytest.raises((TypeError, ValueError), match=field):
                rainflow_miner_damage(**{**data, field: value})
    with pytest.raises(ValueError, match="stress_history"):
        rainflow_miner_damage(pd.Series([np.nan, np.nan]), 3, 1000, "none")


@pytest.mark.parametrize("use_api", [False, True], ids=["record", "api"])
@pytest.mark.parametrize("update", ["assign", "copy"])
def test_ec3_rechecks_cutoff_at_calculation(use_api, update):
    name = "EC3:Cat100:air"
    # Work on a private copy so assignment cannot alter the cached catalogue.
    curve = api.get_curve(name) if use_api else library.get_library_curve(name).model_copy()
    for bad in [*_BAD_MEASUREMENTS, None, 0, -1, pd.NA]:
        if update == "copy":
            curve = curve.model_copy(update={"cutoff_mpa": bad})
        else:
            curve.cutoff_mpa = bad
        with pytest.raises((TypeError, ValueError), match="cutoff_mpa"):
            if use_api:
                api.calculate_endurance(curve, 100)
            else:
                curve.cycles(100)

    curve.cutoff_mpa = np.int32(40)
    stresses = np.array([39, 40, 100], dtype=np.int32)
    life = api.calculate_endurance(curve, stresses) if use_api else curve.cycles(stresses)
    assert life == pytest.approx([np.inf, 10**16.036 / 40**5, 10**12.301 / 100**3])


@pytest.mark.parametrize("environment", ["air", "seawater_cp"])
@pytest.mark.parametrize("cls", ["B", "E", "F"])
def test_abs_plate_thickness_parameters(cls, environment):
    name = f"ABS:{cls}:{environment}"
    for curve in (library.get_library_curve(name), api.get_curve(name)):
        assert (curve.thickness_ref, curve.thickness_exponent) == (22.0, 0.25)


def test_abs_e_thickness_corrected_life():
    # ABS June 2020, Section 3, 3.1.4 Eq. (3.1) and Table 1.
    curve = api.get_curve("ABS:E:air")
    for t in (22, 25):
        stress = 100 * algebra.thickness_factor(
            np.int32(t), curve.thickness_ref, curve.thickness_exponent
        )
        expected = 1.04e12 / 100**3 * (22 / t)**0.75
        assert api.calculate_endurance(curve, stress) == pytest.approx(expected)


@pytest.mark.parametrize("use_api", [False, True], ids=["record", "api"])
def test_ec3_stress_rows_keep_masks(use_api):
    name = "EC3:Cat100:air"
    for stress in ([np.ma.array([100], mask=True)], pd.Series([np.nan, np.nan])):
        with pytest.raises((TypeError, ValueError), match="stress_range"):
            if use_api:
                api.calculate_endurance(api.get_curve(name), stress)
            else:
                library.get_library_curve(name).cycles(stress)
