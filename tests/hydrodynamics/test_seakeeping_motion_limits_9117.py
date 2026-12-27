"""Seakeeping DOF criteria taken from a cited motion-limits file (#9117).

Packaged values: NORDFORSK (1987) as tabulated in Stevens and Parsons (2002),
Marine Technology 39(1), Tables 7 and 8. They are RMS; Table 6 of the same
paper gives significant single amplitude = 2 * RMS, the workflow's 2*sqrt(m0).
"""

import math

import numpy as np
import pytest

from digitalmodel.vessel_seakeeping.workflow import router


def _cfg(tmp_path, dof, motion_limits=None):
    block = {
        "required_operability_pct": 50.0,
        "output_dir": str(tmp_path),
        "rao_frequency_rad_s": [0.4, 0.8, 1.2, 2.0],
        "sea_states": [{"hs": 1.0, "tp": 8.0, "probability": 1.0}],
        "dofs": [{"name": "roll", "rao_amplitude": [1.0, 1.0, 1.0, 1.0], "unit": "deg", **dof}],
    }
    if motion_limits is not None:
        block["motion_limits"] = motion_limits
    return {"basename": "limits", "_config_dir_path": str(tmp_path), "vessel_seakeeping": block}


NAVAL = {"vessel_class": "naval_vessel", "operation": "general"}


def test_naval_roll_limit_is_doubled_rms_and_names_source(tmp_path):
    out = router(_cfg(tmp_path, {"limit": "roll"}, NAVAL))["vessel_seakeeping"]
    # Table 7: naval vessel roll 4.0 deg RMS -> 8.0 deg significant.
    assert math.isclose(out["dofs"][0]["criterion"], 8.0, rel_tol=1e-9)
    limits = out["motion_limits"]
    assert "NORDFORSK" in limits["source"] and "Table 7" in limits["source"]
    assert limits["dofs"]["roll"] == {
        "axis": "roll", "value": 4.0, "unit": "deg", "statistic": "rms"}


@pytest.mark.parametrize("vessel_class, operation, axis, unit, rms", [
    ("merchant_ship", "general", "vertical_acceleration", "g", 0.15),   # first entry
    ("fast_small_craft", "general", "lateral_acceleration", "g", 0.1),
    ("any_vessel", "heavy_manual_work", "lateral_acceleration", "g", 0.07),
    ("any_vessel", "cruise_liner", "roll", "deg", 2.0),                 # last entry
])
def test_table_values_on_the_edge(tmp_path, vessel_class, operation, axis, unit, rms):
    dof = {"limit": axis, "unit": unit}
    spec = {"vessel_class": vessel_class, "operation": operation}
    out = router(_cfg(tmp_path, dof, spec))["vessel_seakeeping"]
    assert math.isclose(out["dofs"][0]["criterion"], 2 * rms, rel_tol=1e-9)


def test_project_file_with_significant_statistic(tmp_path):
    (tmp_path / "limits.yml").write_text(
        "source: project basis rev A\nstatistic: significant\n"
        "vessel_classes:\n  barge:\n    lift:\n      roll: {value: 3, unit: deg}\n")
    spec = {"vessel_class": "barge", "operation": "lift", "file": "limits.yml"}
    out = router(_cfg(tmp_path, {"limit": "roll"}, spec))["vessel_seakeeping"]
    assert out["dofs"][0]["criterion"] == 3.0
    assert out["motion_limits"]["source"] == "project basis rev A"


def _write(tmp_path, text):
    (tmp_path / "bad.yml").write_text(text)
    return {"vessel_class": "cls", "operation": "op", "file": "bad.yml"}


_HEAD = "source: s\nstatistic: rms\nvessel_classes:\n  cls:\n    op:\n      roll: "


@pytest.mark.parametrize("dof, spec, match", [
    ({"limit": "roll"}, {"vessel_class": "tanker", "operation": "general"}, "vessel_class"),
    ({"limit": "roll"}, {"vessel_class": "naval_vessel", "operation": "diving"}, "operation"),
    ({"limit": "pitch"}, NAVAL, "axis"),
    ({"limit": "roll", "unit": "rad"}, NAVAL, "unit"),
    ({"limit": "roll", "unit": ""}, NAVAL, "unit"),
    ({"limit": "roll", "criterion": 5.0}, NAVAL, "both"),
    ({"limit": "roll"}, None, "motion_limits"),
    ({"limit": True}, NAVAL, "limit"),
    ({"limit": "roll"}, {"vessel_class": None, "operation": "general"}, "vessel_class"),
    ({"limit": "roll"}, {"vessel_class": np.bool_(True), "operation": "general"}, "vessel_class"),
    ({"limit": "roll"}, {"vessel_class": "naval_vessel", "operation": 3}, "operation"),
    ({"limit": "roll"}, "naval_vessel/general", "motion_limits"),
])
def test_refused_selections(tmp_path, dof, spec, match):
    with pytest.raises((ValueError, TypeError), match=match):
        router(_cfg(tmp_path, dof, spec))


@pytest.mark.parametrize("text, match", [
    ("statistic: rms\nvessel_classes: {cls: {op: {roll: {value: 1, unit: deg}}}}\n", "source"),
    ("source: ''\nstatistic: rms\nvessel_classes: {cls: {op: {roll: {value: 1, unit: deg}}}}\n",
     "source"),
    ("source: s\nstatistic: peak\nvessel_classes: {cls: {op: {roll: {value: 1, unit: deg}}}}\n",
     "statistic"),
    (_HEAD + "{value: .nan, unit: deg}\n", "finite"),
    (_HEAD + "{value: .inf, unit: deg}\n", "finite"),
    (_HEAD + "{value: 0.0, unit: deg}\n", "positive"),
    (_HEAD + "{value: -1.0, unit: deg}\n", "positive"),
    (_HEAD + "{value: true, unit: deg}\n", "real scalar"),
    (_HEAD + "{value: '4.0', unit: deg}\n", "real scalar"),
    (_HEAD + "{unit: deg}\n", "real scalar"),
    (_HEAD + "4.0\n", "axis"),
    ("- not a mapping\n", "mapping"),
])
def test_refused_files(tmp_path, text, match):
    spec = _write(tmp_path, text)
    with pytest.raises((ValueError, TypeError), match=match):
        router(_cfg(tmp_path, {"limit": "roll"}, spec))


@pytest.mark.parametrize("criterion", [True, np.bool_(True), "5.0", float("nan"), 0.0, -1.0, 1j])
def test_explicit_criterion_domain(tmp_path, criterion):
    with pytest.raises((ValueError, TypeError)):
        router(_cfg(tmp_path, {"criterion": criterion}))


@pytest.mark.parametrize("criterion", [np.int32(5), np.float64(5.0), 5])
def test_explicit_criterion_numpy_scalars_still_accepted(tmp_path, criterion):
    out = router(_cfg(tmp_path, {"criterion": criterion}))["vessel_seakeeping"]
    assert out["dofs"][0]["criterion"] == 5.0
    assert "motion_limits" not in out


@pytest.mark.parametrize("dof, match", [
    ({"name": True, "criterion": 5.0}, "name"),
    ({"unit": True, "criterion": 5.0}, "unit"),
    ({"unit": None, "criterion": 5.0}, "unit"),
    ({"rao_amplitude": [1.0, float("nan"), 1.0, 1.0], "criterion": 5.0}, "finite"),
    ({"rao_amplitude": [1.0, True, 1.0, 1.0], "criterion": 5.0}, "rao_amplitude"),
    ({"rao_amplitude": [1.0, "1.0", 1.0, 1.0], "criterion": 5.0}, "rao_amplitude"),
    ({"rao_amplitude": [1.0, 1j, 1.0, 1.0], "criterion": 5.0}, "rao_amplitude"),
])
def test_other_dof_inputs_refused(tmp_path, dof, match):
    with pytest.raises((ValueError, TypeError), match=match):
        router(_cfg(tmp_path, dof))


def test_int32_rao_amplitudes_accepted(tmp_path):
    dof = {"rao_amplitude": list(np.ones(4, dtype=np.int32)), "criterion": 5.0}
    out = router(_cfg(tmp_path, dof))["vessel_seakeeping"]
    assert out["dofs"][0]["unit"] == "deg"
