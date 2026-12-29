# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Revision P of the motion_forecast report: workflow worked by hand (#7107).

``generic_vessel_rao`` is a closed form: a second-order response
1 / (1 - r^2 + 2 i zeta r) with r = omega / omega_n, times a roll-off
exp(-(k l)^2) for heave and pitch, and times k x 40 (pitch) or k x 60 (roll),
with k = omega^2 / g. At resonance r = 1 the response is 1 / (2 i zeta).
The values here are written out from that form; no module output is the oracle.
"""
import json
import math
from pathlib import Path
from statistics import pstdev

import pytest

ROOT = Path(__file__).resolve().parents[2]
REPORT = ROOT / "docs/reports/modules/motion_forecast"
G = 9.80665


def k(period_s):
    return (2 * math.pi / period_s) ** 2 / G


HEAVE = 1 / (2 * 0.2) * math.exp(-((k(10.0) * 12.0) ** 2))
PITCH = k(12.0) / (2 * 0.15) * math.exp(-((k(12.0) * 15.0) ** 2)) * 40.0
ROLL = k(13.0) / (2 * 0.06) * 60.0


def assert_workflow_oracle(wf):
    rao = wf["generic_rao_at_resonance"]
    assert rao["heave"]["amplitude"] == pytest.approx(HEAVE, rel=1e-12)
    assert HEAVE == pytest.approx(1.979656, rel=1e-6)
    assert rao["pitch"]["amplitude"] == pytest.approx(PITCH, rel=1e-12)
    assert PITCH == pytest.approx(3.126409, rel=1e-6)
    assert rao["roll"]["amplitude"] == pytest.approx(ROLL, rel=1e-12)
    assert ROLL == pytest.approx(11.910291, rel=1e-6)
    for dof in ("heave", "pitch", "roll"):
        assert rao[dof]["phase_deg"] == pytest.approx(-90.0, abs=1e-9)  # 1 / (2 i zeta) lags by 90 deg
    # Long waves: the mechanical term and the roll-off tend to 1, so heave tends to 1 m/m.
    assert wf["heave_at_0_01_rad_s"] == pytest.approx(1.0, abs=5e-4)
    # Router run: 16 components, 60 s horizon at dt 0.5 s gives 121 samples from 0 to 60 s.
    run = wf["router_run"]
    assert run["n_components"] == 16 and run["horizon"] == 60.0
    assert run["n_samples"] == 121 and run["t_first"] == 0.0 and run["t_last"] == 60.0
    assert run["significant"]["surge"] == run["significant"]["sway"] == run["significant"]["yaw"] == 0.0
    # F26 (open): an empty config runs the built-in sea, 48 components over 90 s.
    assert wf["f26_empty_config"] == {"n_components": 48, "horizon": 90.0, "n_samples": 451}
    # F27 (open): the generic RAO ignores the heading; roll in head seas equals beam seas.
    assert wf["f27_roll_head_over_beam"] == 1.0


def results():
    return json.loads((REPORT / "results.json").read_text(encoding="utf-8"))


def builder():
    import importlib.util
    spec = importlib.util.spec_from_file_location(
        "motion_forecast_report", ROOT / "scripts/reports/build_motion_forecast_module_report.py")
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def test_committed_workflow_results_match_hand_calculation():
    assert_workflow_oracle(results()["workflow"])


def test_api_replay_matches_workflow_hand_calculation():
    assert_workflow_oracle(builder().calculate_workflow())


def test_resonance_amplitudes_use_reproducible_report_precision():
    # The roll-off can differ by one binary digit across NumPy builds.
    rao = builder().calculate_workflow()["generic_rao_at_resonance"]
    assert {dof: row["amplitude"] for dof, row in rao.items()} == {
        "heave": round(HEAVE, 12), "pitch": round(PITCH, 12), "roll": round(ROLL, 12),
    }


def test_reported_significant_motion_uses_twice_population_std_at_report_precision():
    from digitalmodel.motion_forecast.workflow import router

    report = builder()
    cfg = {key: dict(report.WORKFLOW[key]) for key in ("sea", "rao", "asset")}
    samples = router({"motion_forecast": cfg})["motion_forecast"]["results"]["dof"]
    expected = {dof: round(2 * pstdev(values), 12) for dof, values in samples.items()}
    assert report.calculate_workflow()["router_run"]["significant"] == expected


def test_boolean_is_not_a_resonance_period():
    report = builder()
    report.WORKFLOW["resonance_periods_s"]["heave"] = True
    with pytest.raises((TypeError, ValueError), match="heave period"):
        report.calculate_workflow()


def test_roll_off_dropped_fails_workflow_oracle():
    case = builder().calculate_workflow()
    case["generic_rao_at_resonance"]["heave"]["amplitude"] = 1 / (2 * 0.2)
    with pytest.raises(AssertionError):
        assert_workflow_oracle(case)


def test_report_shows_revision_p():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "5.13 Config entry point: workflow" in text
    assert "<b>F26, open (revision P).</b>" in text and "<b>F27, open (revision P).</b>" in text
    (rev_p,) = [c for c in json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
                if c["revision"] == "P"]
    assert "workflow" in rev_p["change"]
