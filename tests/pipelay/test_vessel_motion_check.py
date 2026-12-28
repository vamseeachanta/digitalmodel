"""Pipelay motion check at CoG and stern roller over headings (#3829). SYNTHETIC RAOs only."""
import numpy as np
import pytest
import yaml

from digitalmodel.marine_ops.installation.models import CraneTipConfig
from digitalmodel.pipelay.vessel_motion import (
    governing_heading_summary,
    lay_point_motion_check,
    run_vessel_motion,
    synthetic_vessel,
)
from digitalmodel.pipelay.workflow import router
from tests.pipelay.test_pipelay_workflow import JLAY_INPUT


@pytest.fixture(scope="module")
def check():
    return lay_point_motion_check(synthetic_vessel(), CraneTipConfig(-70.0, 0.0, 10.0),
                                  hs_m=2.0, tp_s=9.0, point_name="stern_roller")


def test_worked_example_governing_heading_cog_vs_stern(check):
    """Synthetic set: CoG heave = (0.7 + 0.3 sin b) H(w), largest at b = 90 deg (beam).

    At the stern roller (x = -70 m, y = 0) heave_pt = heave + 70 * pitch[rad];
    pitch scales with cos b, so the pitch term moves the governing heading to
    0 deg (180 deg gives the same value; the first maximum is reported).
    Pitch is a rigid-body angle and the same at both locations.
    """
    cog, stern = check["locations"]["cog"]["governing"], check["locations"]["stern_roller"]["governing"]
    for key in ("heave_m", "heave_velocity_m_s", "heave_acceleration_m_s2"):
        assert cog[key]["heading_deg"] == 90.0
        assert stern[key]["heading_deg"] == 0.0
        assert stern[key]["mpm"] > cog[key]["mpm"]
    assert cog["pitch_deg"] == stern["pitch_deg"]
    # Pinned worked-example values (Hs 2 m, Tp 9 s, 3 h, gamma 3.3).
    assert cog["heave_m"]["mpm"] == pytest.approx(2.862, abs=1e-3)
    assert stern["heave_acceleration_m_s2"]["mpm"] == pytest.approx(6.363, abs=1e-3)
    assert "stern_roller" in governing_heading_summary(check)


def test_point_at_cog_reproduces_cog(check):
    c = lay_point_motion_check(synthetic_vessel(), CraneTipConfig(0.0, 0.0, 0.0), hs_m=2.0, tp_s=9.0,
                               point_name="lay_tower")
    a, b = c["locations"]["cog"]["by_heading"], c["locations"]["lay_tower"]["by_heading"]
    assert [r["heave_m"]["mpm"] for r in a] == pytest.approx([r["heave_m"]["mpm"] for r in b])


def test_significant_relations(check):
    """Significant acceleration <= w_max^2 * significant displacement on the 0.2-2.0 rad/s grid."""
    for row in check["locations"]["stern_roller"]["by_heading"]:
        assert row["heave_acceleration_m_s2"]["significant"] <= 4.0 * row["heave_m"]["significant"] + 1e-12
        assert row["heave_m"]["mpm"] >= row["heave_m"]["significant"]


def test_config_validation():
    with pytest.raises(ValueError):
        run_vessel_motion({"raos": "synthetic", "point": {"x_m": 1.0}, "hs_m": 2.0, "tp_s": 9.0})
    with pytest.raises(ValueError):
        run_vessel_motion({"raos": "synthetic", "point": {"x_m": 0, "y_m": 0, "z_m": 0},
                           "hs_m": 2.0, "tp_s": 9.0, "extra": 1})


def test_jlay_workflow_optional_screening_step(tmp_path):
    cfg = yaml.safe_load(JLAY_INPUT.read_text(encoding="utf-8"))
    cfg["pipelay"]["outputs"]["directory"] = str(tmp_path)
    cfg["pipelay"]["vessel_motion"] = {
        "raos": "synthetic", "hs_m": 2.0, "tp_s": 9.0,
        "point": {"name": "stern_roller", "x_m": -70.0, "y_m": 0.0, "z_m": 10.0}}
    out = router(cfg)["pipelay"]
    vm = out["vessel_motion"]
    assert vm["screening_status"] == "information"
    assert vm["locations"]["stern_roller"]["governing"]["heave_m"]["heading_deg"] == 0.0
    assert out["screening_status"] == "pass"  # motion screening does not change the verdict


def _motion_input():
    raos = dict(frequencies_rad_s=[.5, .7, .9], headings_deg=[0])
    for dof in ("heave", "pitch", "roll", "yaw", "surge", "sway"):
        raos[dof] = {"amplitude": [[0]] * 3}
    raos["heave"] = dict(amplitude=[[1]] * 3, phase=[[0]] * 3)
    raos["pitch"] = dict(amplitude=[[np.degrees(.02)]] * 3, phase=[[180]] * 3)
    return dict(raos=raos, hs_m=2, tp_s=9, point=dict(x_m=50, y_m=0, z_m=0))


def test_missing_pitch_phase_cannot_establish_cancellation():
    cfg = _motion_input()
    rows = run_vessel_motion(cfg)["locations"]
    # Unit heave minus 50 m times -0.02 rad/m doubles the point response.
    assert rows["lay_point"]["governing"]["heave_m"]["mpm"] == pytest.approx(3.760034)
    del cfg["raos"]["pitch"]["phase"]
    with pytest.raises(ValueError, match="pitch phase"):
        run_vessel_motion(cfg)


@pytest.mark.parametrize("key,bad", [("headings_deg", [None]), ("headings_deg", []),
                                      ("headings_deg", [[0]]), ("frequencies_rad_s", [.5, .7, np.nan]),
                                      ("frequencies_rad_s", [[.5, .7, .9]])])
def test_invalid_motion_axes(key, bad):
    cfg = _motion_input()
    cfg["raos"][key] = bad
    with pytest.raises(ValueError):
        run_vessel_motion(cfg)


def test_boolean_wave_height():
    with pytest.raises(TypeError, match="hs_m"):
        run_vessel_motion(dict(_motion_input(), hs_m=True))
