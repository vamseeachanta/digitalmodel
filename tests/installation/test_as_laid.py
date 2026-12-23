"""Hand checks for S-lay transfer. Arithmetic in docs/domains/installation/as-laid.md."""

import math

import pytest

from digitalmodel.installation.pipelay.as_laid import screen_as_laid, touchdown_state
from digitalmodel.subsea.pipeline.free_span import PipeSpanInput
from digitalmodel.subsea.pipeline.global_buckling import SoilResistance
from scripts.pipelay.as_laid import worked_example

LAY = dict(
    tip_tension_N=500_000,
    stinger_radius_m=200,
    water_depth_m=140,
    lay_weight_N_m=1_000,
    tension_retained=0.5,
    curvature_retained=0.2,
)


def test_tangent_stinger_and_retained_state():
    # With cos(phi) = 4/5 the stinger drops 40 m and the catenary drops 100 m.
    state = touchdown_state(**LAY)
    assert math.cos(state.line.lift_off_angle_rad) == pytest.approx(0.8)
    assert state.line.departure_height_m == pytest.approx(100)
    assert state.line.suspended_length_m == pytest.approx(300)
    assert state.line.horizontal_tension_n == pytest.approx(400_000)
    assert state.line.catenary_parameter_m == pytest.approx(400)
    assert state.residual_tension_N == pytest.approx(200_000)
    assert state.residual_curvature_per_m == pytest.approx(0.0005)

    # T = 600 kN gives h = 105 m, H = 495 kN on the same stinger.
    higher = touchdown_state(**(LAY | {"tip_tension_N": 600_000}))
    assert higher.residual_tension_N == pytest.approx(247_500)
    assert higher.residual_curvature_per_m == pytest.approx(0.2 / 495)

    # R = 500 m gives h = 70 m, H = 430 kN at the same lift-off tension.
    other = touchdown_state(**(LAY | {"stinger_radius_m": 500}))
    assert other.residual_tension_N == pytest.approx(215_000)
    assert other.residual_curvature_per_m == pytest.approx(0.2 / 430)


def test_hand_checks_for_both_load_cases():
    results = worked_example()
    for name, force, ratio, uplift, sag, il, cf, damage in (
        ("relaxed", -314410.59, 0.428235, 0, 0, 0.520962, 0.520962, 0.253451),
        (
            "retained",
            -114410.59,
            0.155830,
            57.2053,
            0.036,
            0.791864,
            0.790729,
            0.00144058,
        ),
    ):
        case = results[name]
        assert case["effective_axial_force_N_tension_positive"] == pytest.approx(
            force, abs=0.01
        )
        assert case["Hobbs_mode"] == "3"
        assert case["Hobbs_utilisation"] == pytest.approx(ratio, abs=1e-6)
        assert case["crest_uplift_N_m"] == pytest.approx(uplift)
        assert case["sag_m"] == pytest.approx(sag)
        assert case["fn_IL_Hz"] == pytest.approx(il, abs=1e-6)
        assert case["fn_CF_Hz"] == pytest.approx(cf, abs=1e-6)
        assert case["VIV_damage_per_year"] == pytest.approx(damage, rel=5e-6)
    assert results["relaxed"]["download_margin_N_m"] is None
    assert results["retained"]["download_margin_N_m"] == pytest.approx(1192.795)


def test_local_pressure_spread_on_the_same_section():
    results = worked_example()
    # DNV plastic term uses f_y = 0.96 x 400 = 384 MPa (DNV-OS-F101 2013
    # Eqs. 5.4, 5.12; #5792): p_p = 38.4 MPa and the collapse cubic changes
    # sign between 33.74494 and 33.74495 MPa. API keeps SMYS = 400 MPa.
    assert results["collapse_MPa"] == pytest.approx(
        {
            "DNV-ST-F101 model": 33.74495,
            "API RP 1111": 32.33825,
            "DNV_minus_API": 1.40669,
        },
        abs=1e-5,
    )
    assert results["propagation_MPa"] == pytest.approx(
        {
            "DNV-OS-F101 (2013)": 7.51319,
            "API RP 1111": 7.24101,
            "DNV_minus_API": 0.27218,
        },
        abs=1e-5,
    )


def _screen(span, **changes):
    return screen_as_laid(
        touchdown_state(**(LAY | changes)),
        span=span,
        soil=SoilResistance(0.5, 0.7),
        operating_weight_N_m=1_000,
        cover_weight_N_m=250,
        thermal_expansion_per_K=1e-5,
        temperature_rise_K=10,
        pressure_rise_pa=2e6,
        poisson_ratio=0.30,
    )


def _span(length=24, **kwargs):
    return PipeSpanInput(
        od_m=0.3,
        wt_m=0.015,
        span_length_m=length,
        e_modulus_pa=200e9,
        content_density_kgm3=1_200,
        current_velocity_ms=0.30,
        **kwargs,
    )


def test_curvature_alone_changes_sag_frequency_and_damage():
    span = _span()
    straight = _screen(span, curvature_retained=0)
    curved = _screen(span)
    assert straight.lateral == curved.lateral
    assert straight.span.fn_IL_hz == pytest.approx(0.789593)
    assert straight.span.damage_per_year == pytest.approx(0.00152008, rel=5e-6)
    assert curved.span.damage_per_year < straight.span.damage_per_year
    assert span.sag_m == span.effective_axial_force_N == 0


def test_net_tension_is_retained_for_the_span_only():
    # +400 kN residual less 314.411 kN expansion. No compressive driving force.
    result = _screen(_span(), tension_retained=1)
    assert result.effective_axial_force_N == pytest.approx(85589.41)
    assert result.lateral is None
    assert result.crest_uplift_N_m == 0
    assert result.download_margin_N_m is None
    assert result.span.fn_IL_hz == pytest.approx(0.990521)


def test_unstable_span_stops_the_chain():
    # Euler load at 50 m is about 108 kN, below 114.411 kN compression.
    with pytest.raises(ValueError, match="axial stability"):
        _screen(_span(length=50))


@pytest.mark.parametrize("field", ["sag_m", "effective_axial_force_N"])
def test_refuse_to_overwrite_span_inputs(field):
    with pytest.raises(ValueError, match=field):
        _screen(_span(**{field: 1.0}))


@pytest.mark.parametrize(
    "field, value",
    [
        ("tip_tension_N", float("nan")),
        ("stinger_radius_m", 0),
        ("lay_weight_N_m", -1),
        ("water_depth_m", 700),
        ("tension_retained", 1.1),
        ("curvature_retained", -0.1),
        ("curvature_retained", float("inf")),
    ],
)
def test_refuse_invalid_or_infeasible_lay(field, value):
    with pytest.raises(ValueError):
        touchdown_state(**(LAY | {field: value}))


def test_published_free_span_hand_check_matches_table_and_solver():
    # #5805 second read, point 2: the doc's stress ranges and cycle counts
    # must reproduce its own damage row and the solver's stress ranges.
    import re
    from pathlib import Path

    doc = (
        Path(__file__).resolve().parents[2]
        / "docs/domains/installation/as-laid.md"
    ).read_text(encoding="utf-8")
    hand = doc.split("### Free-span fatigue", 1)[1].split("## Code spread", 1)[0]
    stresses = re.search(r"gives ([\d.]+) and ([\d.]+) MPa", hand).groups()
    cycles = re.search(r"gives ([\d.,]+) million and ([\d.,]+) million", hand).groups()
    row = re.search(r"\| Annual VIV damage \| ([\d.]+) \| ([\d.]+) \|", doc).groups()
    results = worked_example()
    for name, retained, s, n, d in zip(
        ("relaxed", "retained"), ({"tension_retained": 0, "curvature_retained": 0}, {}),
        stresses, cycles, row,
    ):
        span = _screen(_span(), **retained).span
        assert float(s) == pytest.approx(span.il_stress_mpa, rel=1e-6)
        n_cycles = float(n.replace(",", "")) * 1e6
        damage = results[name]["fn_IL_Hz"] * 31_557_600 / n_cycles
        assert damage == pytest.approx(float(d), rel=5e-6)
        assert damage == pytest.approx(results[name]["VIV_damage_per_year"], rel=5e-6)
