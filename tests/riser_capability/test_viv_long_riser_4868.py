"""Long-riser path of the VIV screen (#4868, PRO-129): hand-worked checks."""

import numpy as np
import pytest

from digitalmodel.orcaflex.viv_screening import BeamProperties
from digitalmodel.viv_screening import long_riser
from digitalmodel.viv_screening.workflow import router


def _beam(length=1000.0):
    return BeamProperties(length=length, outer_diameter=0.5334, inner_diameter=0.4826,
                          youngs_modulus=207e9, mass_per_length=900.0,
                          effective_tension=4e6, boundary="pinned_pinned")


def test_unit_modal_stress_is_the_pinned_beam_value():
    # Hand: E (OD/2) D (n pi / L)^2 = 207e9 x 0.2667 x 1.3 x (10 pi / 1000)^2
    #     = 207e9 x 0.2667 = 5.52069e10; x 1.3 = 7.176897e10; x 9.8696044e-4 = 7.083313e7 Pa.
    assert long_riser.unit_modal_stress_mpa(10, _beam(), 1.3) == pytest.approx(70.83313, rel=1e-6)
    # Mode stress grows with the square of the mode number.
    assert long_riser.unit_modal_stress_mpa(20, _beam(), 1.3) == pytest.approx(4 * 70.83313, rel=1e-6)


def test_power_in_length_of_a_linear_profile():
    # U falls from 1.0 m/s at the top to 0 at the bottom; with f D = 0.1 m/s the response
    # range 4 <= U/(f D) <= 8 is 0.4 <= U <= 0.8: 40 % of the length, and the integral of
    # U^3 dz is L (0.8^4 - 0.4^4) / 4 = L (0.4096 - 0.0256) / 4 = 0.096 L.
    length = 1000.0
    z = np.linspace(0.0, length, long_riser.PROFILE_SAMPLES)
    u = 1.0 - z / length
    fraction, energy = long_riser.power_in(0.1 / 1.3, 1.3, z, u)
    assert fraction == pytest.approx(0.4, abs=1e-3)
    assert energy == pytest.approx(0.096 * length, rel=2e-3)


def _rows():
    # Modes 1 and 2 locked in; mode 2 has the longer power-in region under a uniform current.
    return [
        {"mode": 1, "f_n_Hz": 0.01, "cf_lock_in": True, "A_over_D": 0.5},
        {"mode": 2, "f_n_Hz": 0.05, "cf_lock_in": True, "A_over_D": 0.9},
        {"mode": 3, "f_n_Hz": 5.0, "cf_lock_in": False, "A_over_D": 0.0},
    ]


def _settings(speed=0.5):
    return {"design_life_years": 25.0, "dff": 10.0,
            "environment": {"current": {"speed_m_s": speed}}}


class _Viv:
    outer_diameter = 1.3


@pytest.mark.parametrize(
    ("share", "verdict"),
    [(0.05, "pass"), (0.10, "pass"), (0.2, "escalate"), (0.99, "escalate"), (1.5, "fail")],
)
def test_verdict_from_the_damage_share_of_the_allowable(share, verdict):
    # Allowable: one damage over 25 years x DFF 10 = 250 years, so a rate of share/250 per
    # year uses `share` of it. More than 10 % caps the verdict at escalate; more than all fails.
    block = {"power_in_fraction": 0.10, "sensitivity_fractions": [], "length_over_diameter": 769.2}
    result = long_riser.assess(_rows(), _settings(), _beam(), _Viv(), block,
                               lambda stress, row: share / 250.0)
    assert result["verdict"] == verdict
    assert result["damage_share_of_allowable"] == pytest.approx(share)


def test_dominant_mode_and_cutoff():
    # Uniform 0.5 m/s: mode 1 has U/(f D) = 0.5/(0.01 x 1.3) = 38.5, outside 4 to 8 over the
    # whole length (fraction 0); mode 2 has 7.7, inside everywhere (fraction 1).
    block = {"power_in_fraction": 0.10, "sensitivity_fractions": [0.05, 0.20],
             "length_over_diameter": 769.2}
    result = long_riser.assess(_rows(), _settings(), _beam(), _Viv(), block, lambda s, r: 0.0)
    assert result["counted_modes"] == [2]
    assert result["dominant_mode"] == 2
    # Stress range 2 x sigma_2 x A/D = 2 x (70.83313 / 25) x 0.9.
    assert result["stress_range_MPa"] == pytest.approx(2 * 70.83313 / 25 * 0.9, rel=1e-6)
    assert [s["power_in_fraction"] for s in result["sensitivity"]] == [0.05, 0.20]
    assert result["assumed_inputs"] == {"power_in_fraction": 0.10}
    assert "not modelled" in result["caveat"]


def _cfg(**long_block):
    block = {"power_in_fraction": 0.1, "sensitivity_fractions": [0.05, 0.2], **long_block}
    return {"basename": "viv_screening", "viv_screening": {
        "design_life_years": 25.0, "dff": 10.0, "n_modes": 60,
        "structure": {"length_m": 1000.0, "outer_diameter_m": 0.5334, "inner_diameter_m": 0.4826,
                      "hydrodynamic_diameter_m": 1.3, "youngs_modulus_Pa": 207e9,
                      "mass_per_length_kg_m": 900.0, "effective_tension_N": 4e6,
                      "boundary": "pinned_pinned"},
        "environment": {"kinematic_viscosity_m2_s": 1.19e-6, "mass_ratio": 0.7, "damping_ratio": 0.01,
                        "current": {"profile": [{"depth_m": 0, "speed_m_s": 1.0},
                                                {"depth_m": 1000, "speed_m_s": 0.0}]},
                        "exposure_fraction": 0.05},
        "sn_curve": {"curve": "F1", "environment": "seawater_cp"},
        "long_riser": block}}


def test_router_replaces_t1_t2_t3_and_keeps_t6(tmp_path):
    cfg = _cfg()
    cfg["viv_screening"]["output_dir"] = str(tmp_path)
    out = router(cfg)["viv_screening"]
    reason = out["escalation"]["reason"]
    assert not any(rule in reason for rule in ("T1:", "T2:", "T3:"))
    # In-line lock-in is still not assessed, so the screen cannot pass (T6).
    assert reason.startswith("T6:") and out["screening_status"] == "escalate"
    lr = out["long_riser_result"]
    assert out["long_riser"] == {"power_in_fraction": 0.1, "sensitivity_fractions": [0.05, 0.2]}
    assert lr["verdict"] == "pass" and lr["dominant_mode"] == 3
    assert lr["damage_share_of_allowable"] < 0.10
    assert "power_in_fraction" in (tmp_path / "viv_screening_viv_screening.csv").read_text()


@pytest.mark.parametrize(
    ("edit", "message"),
    [
        ({"length_m": 100.0}, "longer than 100"),
        ({"boundary": "fixed_fixed", "effective_tension_N": 0.0}, "pinned_pinned"),
    ],
)
def test_router_refuses_a_riser_outside_the_path(tmp_path, edit, message):
    cfg = _cfg()
    cfg["viv_screening"]["structure"].update(edit)
    cfg["viv_screening"]["output_dir"] = str(tmp_path)
    with pytest.raises(ValueError, match=message):
        router(cfg)


@pytest.mark.parametrize(
    ("block", "extra", "message"),
    [
        ({"power_in_fraction": None}, {}, "finite number"),
        ({"power_in_fraction": 1.5}, {}, "between 0 and 1"),
        ({"power_in_fraction": 0.1, "cutoff": 2}, {}, "unknown keys"),
        ({}, {"unit_modal_stress_MPa": 50.0}, "omit unit_modal_stress_MPa"),
        ({}, {"in_line": {"safety_class": "low", "span_type": "well_defined"}}, "does not combine"),
    ],
)
def test_router_refuses_bad_long_riser_inputs(tmp_path, block, extra, message):
    cfg = _cfg(**block)
    cfg["viv_screening"].update(extra, output_dir=str(tmp_path))
    with pytest.raises(ValueError, match=message):
        router(cfg)


def test_missing_power_in_fraction_names_the_assumed_input(tmp_path):
    cfg = _cfg()
    del cfg["viv_screening"]["long_riser"]["power_in_fraction"]
    cfg["viv_screening"]["output_dir"] = str(tmp_path)
    with pytest.raises(ValueError, match="power_in_fraction is required"):
        router(cfg)


def test_short_path_is_unchanged_without_the_block(tmp_path):
    cfg = _cfg()
    del cfg["viv_screening"]["long_riser"]
    cfg["viv_screening"]["output_dir"] = str(tmp_path)
    out = router(cfg)["viv_screening"]
    assert out["escalation"]["reason"].startswith("T1:")
    assert "long_riser_result" not in out


def test_returned_configuration_runs_again(tmp_path):
    cfg = _cfg()
    cfg["viv_screening"]["output_dir"] = str(tmp_path)
    first = router(cfg)
    again = {"basename": "viv_screening",
             "viv_screening": {k: v for k, v in first["viv_screening"].items()
                               if k in _cfg()["viv_screening"] or k == "output_dir"}}
    assert router(again)["viv_screening"]["long_riser_result"]["verdict"] == "pass"


def test_zero_amplitude_dominant_mode_is_indeterminate_at_every_fraction():
    # Mode 2 is counted (uniform 0.5 m/s, U/(f D) = 7.7) but has zero modelled A/D.
    rows = _rows()
    rows[1]["A_over_D"] = 0.0
    block = {"power_in_fraction": 0.10, "sensitivity_fractions": [0.05, 0.20],
             "length_over_diameter": 769.2}
    result = long_riser.assess(rows, _settings(), _beam(), _Viv(), block, lambda s, r: 0.0)
    assert result["verdict"] == "indeterminate"
    assert [s["verdict"] for s in result["sensitivity"]] == ["indeterminate", "indeterminate"]
    assert result["damage_rate_per_year"] is None
