"""NumPy real scalars are accepted like Python numbers (#5992).

Expected values are the Python-float results of the same inputs; only the
scalar type differs.
"""

from dataclasses import replace
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.process_piping import (
    B31WallCase,
    GasPipeline,
    LiquidPipeline,
    PowerPiping,
    ProcessPiping,
    compare_b31_wall_thickness,
)
from digitalmodel.process_piping import flange_rating
from digitalmodel.process_piping.flange_rating import load_rating_table, rated_pressure
from digitalmodel.process_piping.npsh import check_suction, npsh_available
from digitalmodel.process_piping.pressure import (
    PressureDesign,
    hydrotest_pressure,
    pressure_thickness,
)

INT_TYPES = [np.int64, np.int32, np.uint32]


@pytest.fixture
def design():
    # NPS 8 seamless, S = 137.9 MPa, E = W = 1, Y = 0.4.
    return PressureDesign(
        pressure_pa=5000000.0,
        outside_diameter_m=0.219075,
        allowable_stress_pa=137.9e6,
        quality_factor=1,
        weld_strength_factor=1,
        y=0.4,
        corrosion_allowance_m=0,
        mechanical_allowance_m=0,
        mill_tolerance_fraction=0,
    )


@pytest.mark.parametrize("kind", INT_TYPES)
def test_b31_3_pressure_thickness_numpy_int(design, kind):
    # t = P D / (2 (S E W + P Y)) = 5e6 x 0.219075 / (2 x 139.9e6) = 3.91485 mm
    expected = pressure_thickness(design).pressure_thickness_m
    result = pressure_thickness(
        replace(design, pressure_pa=kind(5000000), quality_factor=kind(1))
    )
    assert result.pressure_thickness_m == pytest.approx(expected, rel=1e-15)


@pytest.mark.parametrize("kind", [np.int64, np.int32, np.float32])
def test_b31_comparison_numpy_scalar(kind):
    case = B31WallCase(
        pressure_pa=10e6,
        outside_diameter_m=0.3239,
        corrosion_allowance_m=0.003,
        mill_tolerance_fraction=0.125,
        smys_pa=241e6,
        smts_pa=414e6,
        b31_1=PowerPiping(118e6, 1, 1, 0.4),
        b31_3=ProcessPiping(138e6, 1, 1, 0.4),
        b31_4=LiquidPipeline(0.72, 1),
        b31_8=GasPipeline(0.5, 1, 0.967),
    )
    expected = compare_b31_wall_thickness(case)
    result = compare_b31_wall_thickness(replace(case, pressure_pa=kind(10000000)))
    for got, want in zip(result.results, expected.results):
        assert got.nominal_thickness_m == pytest.approx(want.nominal_thickness_m, rel=1e-6)


@pytest.mark.parametrize("kind", INT_TYPES)
def test_npsh_numpy_int(kind):
    # (101325 - 2339) / (998.2 x 9.80665) - 3.0 - 1.2 = 5.9119644418 m (5.91196)
    npsha = npsh_available(
        surface_pressure_pa_abs=kind(101325),
        vapour_pressure_pa_abs=kind(2339),
        density_kg_m3=998.2,
        surface_height_m=np.int32(-3),
        suction_loss_m=1.2,
    )
    assert npsha == pytest.approx(5.9119644418, abs=1e-10)


def test_hydro_numpy_int_longitudinal_stress():
    values = dict(
        design_pressure_pa=4e6,
        design_allowable_pa=138e6,
        test_allowable_pa=150e6,
        design_temperature_k=423.15,
        test_temperature_k=293.15,
        outside_diameter_m=0.168275,
        minimum_test_wall_m=0.006223,
        test_yield_pa=240e6,
        component_test_limit_pa=10e6,
    )
    expected = hydrotest_pressure(**values, other_longitudinal_stress_pa=0)
    result = hydrotest_pressure(**values, other_longitudinal_stress_pa=np.int32(0))
    assert result.target_pressure_pa == expected.target_pressure_pa


def test_flange_rating_numpy_int_temperature():
    table = load_rating_table(
        Path(__file__).parent / "data" / "b16_5_group_1_1_test_values.yaml"
    )
    result = rated_pressure(table, 150, np.int64(250))
    assert result.rated_pressure_psig == pytest.approx(245.0)


@pytest.mark.parametrize(
    "value, match",
    [
        (np.float64("nan"), "finite"),
        (np.float32("inf"), "finite"),
        (np.int64(0), "positive"),
        (np.int32(-5), "positive"),
        (np.bool_(True), "finite"),
        (np.array([5000000]), "finite"),
        ("5000000", "finite"),
        (None, "finite"),
    ],
)
def test_bad_numpy_inputs_still_refused(design, value, match):
    with pytest.raises(ValueError, match=match):
        pressure_thickness(replace(design, pressure_pa=value))


@pytest.mark.parametrize("value", [np.float64("nan"), np.bool_(False), np.int32(-1)])
def test_bad_numpy_inputs_refused_by_npsh(value):
    with pytest.raises(ValueError):
        npsh_available(
            surface_pressure_pa_abs=101325.0,
            vapour_pressure_pa_abs=2339.0,
            density_kg_m3=998.2,
            surface_height_m=0.0,
            suction_loss_m=value,
        )


# Follow-up to #6166 (after-merge read): fixed-width NumPy arithmetic must not
# change a result. Each case gives the same answer for Python and NumPy inputs.

HYDRO_VALUES = dict(
    design_pressure_pa=4e6,
    design_allowable_pa=138e6,
    test_allowable_pa=150e6,
    design_temperature_k=423.15,
    test_temperature_k=293.15,
    outside_diameter_m=0.168275,
    minimum_test_wall_m=0.006223,
    component_test_limit_pa=10e6,
)


@pytest.mark.parametrize("kind", [int, np.uint32, np.uint64, np.int32, np.int64, np.float32])
def test_hydro_longitudinal_stress_above_yield_refused(kind):
    # Margin 240 - 250 = -10 MPa. A uint32 difference wrapped to
    # 2**32 - 10e6 = 4 284 967 296 Pa and passed a 6.521739 MPa target whose
    # axial stress is 289.260 MPa, above the 240 MPa test yield.
    with pytest.raises(ValueError, match="no yield margin"):
        hydrotest_pressure(
            **HYDRO_VALUES,
            test_yield_pa=kind(240_000_000),
            other_longitudinal_stress_pa=kind(250_000_000),
        )


@pytest.mark.parametrize("kind", [np.uint32, np.int32, np.int64])
def test_hydro_numpy_stresses_match_python(kind):
    # Hoop limit 240 x (ro^2 - ri^2)/(ro^2 + ri^2) = 18.405460 MPa; axial limit
    # with 10 MPa other stress (240 - 10) x (ro^2 - ri^2)/ri^2 = 38.207222 MPa;
    # ro = 84.1375 mm, ri = 77.9145 mm. Target 1.5 x 4 x 150/138 = 6.521739 MPa.
    expected = hydrotest_pressure(
        **HYDRO_VALUES, test_yield_pa=240_000_000, other_longitudinal_stress_pa=10_000_000
    )
    result = hydrotest_pressure(
        **HYDRO_VALUES,
        test_yield_pa=kind(240_000_000),
        other_longitudinal_stress_pa=kind(10_000_000),
    )
    assert result == expected
    assert result.target_pressure_pa == pytest.approx(6.521739e6, abs=1)
    assert result.yield_pressure_limit_pa == pytest.approx(18.405460e6, abs=1)


def test_hydro_most_negative_int32_stress_is_not_wrapped():
    # abs(np.int32(-2**31)) wraps to -2**31 in NumPy; the Python value is
    # 2 147 483 648 Pa (2147.48 MPa), above the 240 MPa yield: refused for the
    # margin, not for a negative magnitude.
    with pytest.raises(ValueError, match="no yield margin"):
        hydrotest_pressure(
            **HYDRO_VALUES,
            test_yield_pa=240e6,
            other_longitudinal_stress_pa=np.int32(-(2**31)),
        )


@pytest.mark.parametrize("value", [np.float64("nan"), None, np.float32("inf")])
def test_hydro_bad_longitudinal_stress_refused(value):
    with pytest.raises(ValueError):
        hydrotest_pressure(**HYDRO_VALUES, test_yield_pa=240e6, other_longitudinal_stress_pa=value)


SUCTION = dict(
    surface_pressure_pa_abs=101325,
    vapour_pressure_pa_abs=2339,
    density_kg_m3=998.2,
    surface_height_m=-3,
    suction_loss_m=1.2,
    required_ratio=1.2,
    required_ratio_basis="test",
)


@pytest.mark.parametrize("kind", [int, float, np.int64, np.int32, np.uint32, np.float32, np.float64])
def test_check_suction_short_head_refused(kind):
    # NPSHa = (101325 - 2339)/(998.2 x 9.80665) - 3 - 1.2 = 5.9119644418 m,
    # below 1.2 x 5 = 6 m by 0.0880355582 m; ratio 5.9119644418/5 = 1.1823928884.
    # np.int64 passed (int64 wrap in the Fraction product); np.float32 raised TypeError.
    result = check_suction(**SUCTION, npshr_m=kind(5))
    assert result.acceptable is False
    assert result.margin_ratio == pytest.approx(1.1823928884, abs=1e-10)
    assert result.npsha_m == pytest.approx(5.9119644418, abs=1e-10)


@pytest.mark.parametrize("kind", [np.int64, np.float32, np.float64])
def test_check_suction_numpy_ratio_and_heads(kind):
    # required_ratio 1 with NPSHr 5 m: 5.9119644418 m >= 5 m, acceptable.
    values = dict(SUCTION, required_ratio=kind(1), surface_height_m=kind(-3))
    result = check_suction(**values, npshr_m=kind(5))
    assert result.acceptable is True
    assert result.npsha_m == pytest.approx(5.9119644418, abs=1e-10)


@pytest.mark.parametrize("value", [np.float64("nan"), None, np.bool_(True), np.int64(0)])
def test_check_suction_bad_npshr_refused(value):
    with pytest.raises(ValueError):
        check_suction(**SUCTION, npshr_m=value)


def test_flange_table_missing_pressure_column_refused():
    # A class row with temperatures but no pressures_psig column is refused.
    data = dict(
        edition="test",
        lowest_row=flange_rating.OLD_LOWEST_ROW,
        group="1.1",
        source="test",
        classes={150: {"temperatures_f": [100, 200]}},
    )
    with pytest.raises(ValueError, match="same length"):
        flange_rating.rating_table_from_mapping(data)


@pytest.mark.parametrize("kind", [np.uint32, np.int32, np.int64, np.float32])
def test_gas_line_numpy_inlet_pressure_matches_python(kind):
    # Isothermal branch: p1^2 = 2.5e13 Pa^2 wraps in uint32/int32 arithmetic.
    from digitalmodel.process_piping.line_sizing import Flow, evaluate_line

    def run(p1):
        flow = Flow("gas", 0.1, 40.0, 1.1e-5, 20_000.0, 4.6e-5, inlet_pressure_pa_abs=p1)
        return evaluate_line(flow, nps=6, schedule="40", velocity_limit_m_s=200)

    expected = run(5_000_000)
    result = run(kind(5_000_000))
    assert expected.method == "isothermal"
    assert result.outlet_pressure_pa_abs == expected.outlet_pressure_pa_abs


# Round 2 of the second reader's review on the follow-up to #6166.

DURATION = np.timedelta64(5, "ns")


@pytest.mark.parametrize("name", ["npshr_m", "required_ratio"])
def test_check_suction_duration_refused_at_validation(name):
    # np.timedelta64 subclasses np.integer; it was taken as 5 and passed
    # 5.9119644418 m against a fictitious 5 m requirement.
    values = dict(SUCTION, required_ratio=1, npshr_m=5)
    values[name] = DURATION
    with pytest.raises(ValueError):
        check_suction(**values)


@pytest.mark.parametrize("name", ["surface_height_m", "suction_loss_m"])
def test_check_suction_duration_refused_at_conversion(name):
    # These heads are converted in check_suction before npsh_available
    # validates them; int() would strip the unit first.
    values = dict(SUCTION, required_ratio=1, npshr_m=5)
    values[name] = DURATION
    with pytest.raises(ValueError):
        check_suction(**values)


@pytest.mark.parametrize(
    "name",
    [
        "surface_pressure_pa_abs",
        "vapour_pressure_pa_abs",
        "density_kg_m3",
        "surface_height_m",
        "suction_loss_m",
    ],
)
def test_npsh_available_duration_refused(name):
    # The reason must be type rejection of that input, not the later
    # boiling check (a 5 ns surface pressure read as 5 Pa is below 2339 Pa).
    values = {k: v for k, v in SUCTION.items() if not k.startswith("required")}
    values[name] = DURATION
    with pytest.raises(ValueError, match=f"^{name} must be a finite"):
        npsh_available(**values)


def test_hydro_duration_stress_refused():
    with pytest.raises(ValueError):
        hydrotest_pressure(
            **HYDRO_VALUES, test_yield_pa=240e6, other_longitudinal_stress_pa=DURATION
        )


def test_gas_line_duration_inlet_pressure_refused():
    from digitalmodel.process_piping.line_sizing import Flow, evaluate_line

    flow = Flow("gas", 0.1, 40.0, 1.1e-5, 20_000.0, 4.6e-5, inlet_pressure_pa_abs=DURATION)
    with pytest.raises(ValueError):
        evaluate_line(flow, nps=6, schedule="40", velocity_limit_m_s=200)


@pytest.mark.skipif(
    np.finfo(np.longdouble).nmant <= np.finfo(np.float64).nmant,
    reason="long double is float64 on this platform",
)
def test_check_suction_long_double_ratio_not_rounded():
    # Equal pressures: NPSHa = 0 + 5 - 0 = 5 m exactly. Requirement
    # 5 x (1 + 2**-55) = 5 + 5/2**55 m > 5 m, a shortfall. float(ratio) == 1
    # compared 5 >= 5 and passed; a lossy ratio is now refused.
    ratio = np.longdouble(1) + np.longdouble(2) ** -55
    assert ratio > 1 and float(ratio) == 1
    case = dict(
        SUCTION,
        surface_pressure_pa_abs=2339,
        surface_height_m=5,
        suction_loss_m=0,
        required_ratio=ratio,
    )
    with pytest.raises(ValueError, match="float64"):
        check_suction(**case, npshr_m=5)


@pytest.mark.skipif(
    np.finfo(np.longdouble).nmant <= np.finfo(np.float64).nmant,
    reason="long double is float64 on this platform",
)
def test_hydro_long_double_stress_not_rounded():
    stress = np.longdouble(10_000_000) + np.longdouble(2) ** -40
    assert float(stress) == 10_000_000
    with pytest.raises(ValueError, match="float64"):
        hydrotest_pressure(**HYDRO_VALUES, test_yield_pa=240e6, other_longitudinal_stress_pa=stress)


def test_check_suction_long_double_exact_value_accepted():
    # np.longdouble(1.2) widens the already rounded float64 1.2 (decimal 1.2
    # is inexact in binary), so float64 holds it exactly and the result is
    # the float64 result:
    # 5.9119644418 m against 1.2 x 5 = 6 m, short.
    result = check_suction(**dict(SUCTION, required_ratio=np.longdouble(1.2)), npshr_m=5)
    assert result.acceptable is False
    assert result.npsha_m == pytest.approx(5.9119644418, abs=1e-10)


# Round 3 of the second reader's review on the follow-up to #6166.


@pytest.mark.parametrize("q", [np.int64(2**62 + 1), np.int64(2**62), np.uint64(2**62 + 1)])
def test_gas_line_numpy_int_flow_not_wrapped(q):
    # 4Q = 2^64 + 4 wraps to 4 in int64, so the screen evaluated 1 m3/s and
    # passed at 73.12 m/s. The actual inlet velocity is 4Q/(pi D^2) =
    # 2.47e20 m/s in the 0.154051 m bore, Re = 1.39e26 > 3e8: both refuse.
    from digitalmodel.process_piping.line_sizing import Flow, evaluate_line

    def run(flow_m3_s):
        flow = Flow(
            "gas", flow_m3_s, 40.0, 1.1e-5, 200.0, 4.6e-5,
            inlet_pressure_pa_abs=np.uint32(5_000_000),
        )
        return evaluate_line(flow, nps=6, schedule="40", velocity_limit_m_s=200)

    with pytest.raises(ValueError, match="Re exceeds"):
        run(int(q))
    with pytest.raises(ValueError, match="Re exceeds"):
        run(q)


@pytest.mark.parametrize("phase", ["liquid", "gas"])
@pytest.mark.parametrize("kind", [np.int32, np.uint32, np.int64])
def test_line_numpy_int_flow_matches_python(phase, kind):
    from digitalmodel.process_piping.line_sizing import Flow, evaluate_line

    def run(flow_m3_s):
        flow = Flow(
            phase, flow_m3_s, 40.0, 1.1e-5, 20_000.0, 4.6e-5,
            inlet_pressure_pa_abs=5_000_000 if phase == "gas" else None,
        )
        return evaluate_line(flow, nps=24, schedule="40", velocity_limit_m_s=200)

    expected = run(1)
    result = run(kind(1))
    assert result.velocity_m_s == expected.velocity_m_s
    assert result.pressure_drop_pa == expected.pressure_drop_pa


@pytest.mark.parametrize("q", [float("nan"), np.float64("nan"), None, "1", np.bool_(True)])
def test_line_bad_flow_refused(q):
    from digitalmodel.process_piping.line_sizing import Flow, evaluate_line

    flow = Flow("liquid", q, 1000.0, 1e-3, 100.0, 4.6e-5)
    with pytest.raises(ValueError, match="flow_m3_s"):
        evaluate_line(flow, nps=6, schedule="40", velocity_limit_m_s=3)


@pytest.mark.parametrize("term", ["pressure", "height"])
def test_suction_large_integer_difference_is_two(term):
    # The inputs differ by 2. Rounding both to binary64 first gives 4.
    a, b = np.int64(2**53 + 3), np.int64(2**53 + 1)
    case = dict(SUCTION, required_ratio=1, density_kg_m3=1)
    if term == "pressure":
        case.update(surface_pressure_pa_abs=a, vapour_pressure_pa_abs=b,
                    surface_height_m=0, suction_loss_m=0, npshr_m=0.3)
        expected = 2 / 9.80665
    else:
        case.update(surface_pressure_pa_abs=2339, surface_height_m=a,
                    suction_loss_m=b, npshr_m=3)
        expected = 2
    result = check_suction(**case)
    assert result.npsha_m == pytest.approx(expected)
    assert result.acceptable is False


@pytest.mark.parametrize("change", [
    dict(npshr_m=np.float64(5e-324)),  # 5.912 / NPSHr overflows
    dict(surface_height_m=-1e308, npshr_m=1e308),  # margin = -2e308 m
    dict(density_kg_m3=np.float64(1e308)),  # rho g overflows
])
def test_suction_refuses_unrepresentable_terms(change):
    with pytest.raises(ValueError, match="overflow"):
        check_suction(**{**SUCTION, "npshr_m": 5, **change})


def test_two_phase_numpy_limit_one_below_velocity():
    # Continuity, NPS 6 Sch 40. At 2**54 m/s, a limit one unit lower fails
    # even though the two values coincide when compared in binary64.
    from digitalmodel.process_piping.line_sizing import Flow, evaluate_line

    bore = (6.625 - 2 * 0.280) * 0.0254
    q = np.pi * bore**2 / 4 * 2**54
    flow = Flow("two_phase", q, 40, None, 0, 0,
                erosional_c_us=1e20, erosional_c_basis="synthetic limit test")
    result = evaluate_line(flow, nps=6, schedule="40",
                           velocity_limit_m_s=np.int64(2**54 - 1))
    assert result.velocity_m_s == 2**54
    assert result.within_velocity_limit is False


@pytest.mark.parametrize("change", [
    dict(phase="gas", inlet_pressure_pa_abs=np.float64(5e-324)),
    dict(phase="gas", inlet_pressure_pa_abs=1e200, fittings_k=1e200),
    dict(phase="two_phase", density_kg_m3=np.float64(5e-324)),
    dict(phase="two_phase", viscosity_pa_s=np.timedelta64(1, "ns")),
])
def test_line_unusable_inputs_refused(change):
    from digitalmodel.process_piping.line_sizing import Flow, evaluate_line

    values = dict(flow_m3_s=0.1, density_kg_m3=40, viscosity_pa_s=1.1e-5,
                  length_m=200, roughness_m=4.6e-5)
    if change["phase"] == "two_phase":
        values.update(erosional_c_us=100, erosional_c_basis="synthetic test")
    with pytest.raises(ValueError):
        evaluate_line(Flow(**{**values, **change}), nps=6, schedule="40",
                      velocity_limit_m_s=200)


@pytest.mark.parametrize("flow_rate,density", [(1e-170, 40), (1e155, 1e-170)])
def test_line_unrepresentable_velocity_square_refused(flow_rate, density):
    # V = 4Q/(pi D^2). At D = 0.154051 m these squares are below the
    # smallest binary64 subnormal and above the largest finite value.
    from digitalmodel.process_piping.line_sizing import Flow, evaluate_line

    flow = Flow("liquid", np.float64(flow_rate), density, 1.1e-5, 200, 4.6e-5)
    with pytest.raises(ValueError, match="velocity"):
        evaluate_line(flow, nps=6, schedule="40", velocity_limit_m_s=200)


@pytest.mark.parametrize("change", [
    dict(resistance=np.nan), dict(resistance=-1), dict(resistance=False),
    dict(velocity=-1), dict(velocity=True), dict(density=True),
])
def test_isothermal_invalid_root_inputs_refused(change):
    from digitalmodel.process_piping.line_sizing import _isothermal_outlet

    values = dict(p1=5e6, density=40, velocity=5, resistance=2000)
    with pytest.raises(ValueError):
        _isothermal_outlet(**{**values, **change})
