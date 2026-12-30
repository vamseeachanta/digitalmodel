"""Code-review fixes in viv_screening found by the module report (#7121).

F1: ``InLineResponse.maximum_amplitude`` takes a range of reduced velocity
V_R = U / (f_n D). Reversed bounds gave the amplitude at the wrong end of the
range, below the true peak (DNV-RP-F105, February 2006, Figure 4-2).
F2: ``n_modes`` refused a NumPy integer, which is a valid count (#6234).
"""

import copy

import numpy as np
import pytest

from digitalmodel.viv_screening import in_line_f105, long_riser
from digitalmodel.viv_screening.inputs import parse_inputs
from digitalmodel.viv_screening.workflow import router, save_echo

CASE = {
    "viv_screening": {
        "design_life_years": 20.0,
        "dff": 3.0,
        "sn_curve": {"curve": "F1", "environment": "seawater_cp"},
        "structure": {
            "length_m": 60.0,
            "outer_diameter_m": 0.2731,
            "inner_diameter_m": 0.2287,
            "youngs_modulus_Pa": 2.07e11,
            "mass_per_length_kg_m": 180.0,
            "effective_tension_N": 0.0,
            "boundary": "pinned_pinned",
        },
        "environment": {
            "kinematic_viscosity_m2_s": 1.19e-6,
            "mass_ratio": 1.8,
            "damping_ratio": 0.01,
            "current": {"speed_m_s": 0.22},
            "exposure_fraction": 0.05,
        },
        "unit_modal_stress_MPa": 45.0,
    }
}


def test_maximum_amplitude_refuses_reversed_range():
    model = in_line_f105.build("normal", "well_defined", 1.8, 0.01)
    # Over V_R 1 to 5 the peak is A_Y,1/D, reached inside the range.
    assert model.maximum_amplitude(1.0, 5.0) == pytest.approx(model.a_1, rel=1e-12)
    with pytest.raises(ValueError, match="v_r_low"):
        model.maximum_amplitude(5.0, 1.0)


@pytest.mark.parametrize("bad", [float("nan"), float("inf")])
def test_maximum_amplitude_refuses_non_finite_bound(bad):
    model = in_line_f105.build("normal", "well_defined", 1.8, 0.01)
    with pytest.raises(ValueError, match="finite"):
        model.maximum_amplitude(1.0, bad)


@pytest.mark.parametrize("np_int", (np.int32, np.int64))
def test_n_modes_accepts_numpy_integer(np_int):
    cfg = copy.deepcopy(CASE)
    cfg["viv_screening"]["n_modes"] = np_int(4)
    settings, _, _ = parse_inputs(cfg)
    assert settings["n_modes"] == 4
    assert type(settings["n_modes"]) is int


@pytest.mark.parametrize("bad", [True, 0, 3.0, np.float64(3.0), "3"])
def test_n_modes_still_refuses_non_integer(bad):
    cfg = copy.deepcopy(CASE)
    cfg["viv_screening"]["n_modes"] = bad
    with pytest.raises(ValueError, match="n_modes"):
        parse_inputs(cfg)


def _riser(tmp_path, points):
    cfg = copy.deepcopy(CASE)
    cfg["default"] = {}
    cfg["_config_dir_path"] = str(tmp_path)
    settings = cfg["viv_screening"]
    settings.update(n_modes=10, long_riser={"power_in_fraction": 0.1})
    del settings["unit_modal_stress_MPa"]
    settings["sn_curve"]["environment"] = "free_corrosion"
    # Pinned beam f1 D = 0.174307927 Hz x 0.2731 m.
    profile = [{"depth_m": z, "speed_m_s": vr * 0.047603495} for z, vr in points]
    settings["environment"].update(mass_ratio=3, damping_ratio=0.065,
                                   exposure_fraction=0.5, current={"profile": profile})
    return cfg


def test_power_in_integrates_both_crossings():
    # U rises from 0 to 1 over 10 m, then falls over 20 m. fD = 0.1 m/s.
    z, u = np.array([0, 10, 30]), np.array([0.0, 1.0, 0.0])
    fraction, energy = long_riser.power_in(0.5, 0.2, z, u)
    assert fraction == pytest.approx(0.4)
    assert energy == pytest.approx(30 * (0.8**4 - 0.4**4) / 4)


def test_power_in_requires_one_speed_per_depth():
    z = np.array([0, 20, 50, 100])
    u = np.full(4, 0.6)
    # Reduced velocity is 6 everywhere, so the integral is 100 * 0.6**3.
    assert long_riser.power_in(0.5, 0.2, z, u) == pytest.approx((1, 21.6))
    for depths, speeds in ((z, u[:-1]), (z[:-1], u)):
        with pytest.raises(ValueError, match="speed.*depth"):
            long_riser.power_in(0.5, 0.2, depths, speeds)


def test_exact_power_in_crossing_changes_verdict(tmp_path):
    cfg = _riser(tmp_path, [(15.002, 2), (21.003, 6), (27.004, 2)])
    result = router(cfg)["viv_screening"]["long_riser_result"]
    # Half the triangular profile lies above Vr = 4. F1 life at 31.7129 MPa.
    assert result["counted_modes"] == [1]
    assert result["life_years"] == pytest.approx(10**11.222 / (31.7129**3 * 2750370), rel=1e-5)
    assert result["verdict"] == "fail"


@pytest.mark.parametrize("name,value", [("dff", 0.5), ("damping_ratio", np.bool_(True))])
def test_fatigue_inputs_cannot_reduce_requirement_or_damage(tmp_path, name, value):
    cfg = _riser(tmp_path, [(0, 6)])
    settings = cfg["viv_screening"]
    del settings["long_riser"]
    settings.update(dff=1, unit_modal_stress_MPa=10)
    target = settings if name == "dff" else settings["environment"]
    target[name] = value
    with pytest.raises(ValueError, match=name):
        router(cfg)


def test_echo_preserves_input_yaml(tmp_path):
    cfg = _riser(tmp_path, [(0, 6)])
    source = tmp_path / "riser.yml"
    original = "# original\nproject: example\n"
    source.write_text(original, encoding="utf-8")
    cfg["_config_file_path"] = str(source)
    cfg["viv_screening"]["output_dir"] = "."
    save_echo(router(cfg))
    assert source.read_text(encoding="utf-8") == original
    assert "screening_status" in (tmp_path / "riser_echo.yml").read_text(encoding="utf-8")


def test_envelope_stops_at_riser_end(tmp_path):
    cfg = _riser(tmp_path, [(0, 4.1), (60, 4.1), (120, 6)])
    result = router(cfg)["viv_screening"]["long_riser_result"]
    assert result["life_years"] == pytest.approx(2050.62, rel=1e-5)
    assert result["verdict"] == "pass"
    cfg = _riser(tmp_path, [(0, 4), (120, 6)])
    assert parse_inputs(cfg)[0]["current_envelope_m_s"]["maximum"] == pytest.approx(5 * 0.047603495)


def test_incomplete_coverage_clears_old_pass(tmp_path):
    cfg = router(_riser(tmp_path, [(0, 4.1)]))
    assert cfg["viv_screening"]["long_riser_result"]["verdict"] == "pass"
    cfg["viv_screening"]["n_modes"] = 1
    cfg["viv_screening"]["environment"]["current"] = {"speed_m_s": 6 * 0.047603495}
    result = router(cfg)["viv_screening"]
    assert result["screening_status"] == "escalate"
    assert "long_riser_result" not in result


@pytest.mark.parametrize("velocity", [(np.nan,), (np.nan, 5), (17, 1)])
def test_invalid_reduced_velocity_cannot_clear_response(velocity):
    model = in_line_f105.build("low", "very_well_defined", 2, 0)
    check = model.amplitude if len(velocity) == 1 else model.cross_flow_possible
    with pytest.raises(ValueError):
        check(*velocity)


@pytest.mark.parametrize("frequency", [np.nan, 0, -1])
def test_power_in_requires_positive_frequency(frequency):
    z, u = np.array([0, 50, 100]), np.full(3, 1.2)
    assert long_riser.power_in(1, 0.2, z, u) == pytest.approx((1, 172.8))
    with pytest.raises(ValueError, match="frequency"):
        long_riser.power_in(frequency, 0.2, z, u)


def test_echo_fallback_does_not_overwrite_existing_file(tmp_path):
    """Second reader, round 2: an independent riser_echo.yml must survive."""
    cfg = _riser(tmp_path, [(0, 6)])
    source = tmp_path / "riser.yml"
    original = "# original\nproject: example\n"
    source.write_text(original, encoding="utf-8")
    other = tmp_path / "riser_echo.yml"
    second = "project: second-design\n"
    other.write_text(second, encoding="utf-8")
    cfg["_config_file_path"] = str(source)
    cfg["viv_screening"]["output_dir"] = "."
    result = router(cfg)
    save_echo(result)
    save_echo(result)
    assert source.read_text(encoding="utf-8") == original
    assert other.read_text(encoding="utf-8") == second
    for name in ("riser_echo_2.yml", "riser_echo_3.yml"):
        assert "screening_status" in (tmp_path / name).read_text(encoding="utf-8")
