"""Mooring fatigue gives no verdict on missing or unusable inputs (#3282)."""

import math
from pathlib import Path

import pytest
import yaml

from digitalmodel.mooring_fatigue.workflow import router

PACKAGED = (
    Path(__file__).resolve().parents[2]
    / "src/digitalmodel/base_configs/modules/mooring_fatigue/mooring_fatigue.yml"
)
STRESS = {"material": "CHAIN",
          "stress_range_bins": [{"stress_range_MPa": 100.0, "n_cycles": 1.0e5}]}
TENSION = {"material": "CHAIN", "area_mm2": 1000.0,
           "tension_range_bins": [{"tension_range_kN": 100.0, "n_cycles": 1.0e5}]}
HISTORY = {"material": "CHAIN", "stress_history_MPa": [0.0, 100.0, 0.0, 100.0, 0.0],
           "n_repeats": 1000}
UNUSABLE = (0.0, -1.0, math.nan, math.inf, True)


def _run(tmp_path, line=STRESS, **settings):
    base = {"design_life_years": 25.0, "dff": 10.0, "output_dir": str(tmp_path / "results"),
            "sn_curve": {"curve": "DNVGL-OS-E301:studless_chain"}, "lines": [line]}
    return router({"mooring_fatigue": {**base, **settings}})["mooring_fatigue"]


def _refused(tmp_path, message, line=STRESS, **settings):
    with pytest.raises(ValueError, match=message):
        _run(tmp_path, line, **settings)
    assert not (tmp_path / "results").exists()


@pytest.mark.parametrize("line", [STRESS, TENSION, HISTORY], ids=["stress", "tension", "history"])
def test_complete_case_still_runs(tmp_path, line):
    assert _run(tmp_path, line)["governing_damage"] > 0.0


def test_stress_and_tension_routes_agree(tmp_path):
    # 100 kN over 1000 mm2 is 100 MPa, so both routes carry the same damage.
    assert _run(tmp_path, TENSION)["governing_damage"] == pytest.approx(
        _run(tmp_path, STRESS)["governing_damage"], rel=1e-12)


def test_damage_scales_with_history_repeats(tmp_path):
    once = _run(tmp_path, {**HISTORY, "n_repeats": 1})["governing_damage"]
    assert _run(tmp_path, HISTORY)["governing_damage"] == pytest.approx(1000 * once, rel=1e-12)


@pytest.mark.parametrize("area", UNUSABLE)  # MF02
def test_unusable_area(tmp_path, area):
    _refused(tmp_path, "area_mm2", {**TENSION, "area_mm2": area})


@pytest.mark.parametrize("repeats", UNUSABLE)  # MF03
def test_unusable_history_repeats(tmp_path, repeats):
    _refused(tmp_path, "n_repeats", {**HISTORY, "n_repeats": repeats})


def test_history_needs_a_repeat_count(tmp_path):  # MF03
    line = {key: value for key, value in HISTORY.items() if key != "n_repeats"}
    _refused(tmp_path, "n_repeats is required", line)
    assert _run(tmp_path, {**line, "n_histories": 1000})["governing_damage"] > 0.0


def test_nonfinite_history_sample(tmp_path):
    _refused(tmp_path, "history samples", {**HISTORY, "stress_history_MPa": [0, math.nan, 0]})


@pytest.mark.parametrize("name", ["design_life_years", "dff"])  # MF04
@pytest.mark.parametrize("value", UNUSABLE)
def test_unusable_life_or_dff(tmp_path, name, value):
    _refused(tmp_path, name, **{name: value})


def test_competing_load_inputs(tmp_path):  # MF05
    _refused(tmp_path, "one load input", {**STRESS, **TENSION})


@pytest.mark.parametrize("line, message", [  # MF05
    ({**STRESS, "stress_range_bins": [
        {"stress_range_MPa": 1.0, "n_cycles": 1.0, "cycles": 1.0e9}]}, "n_cycles is given more"),
    ({**TENSION, "cross_section_area_mm2": 2000.0}, "area_mm2 is given more"),
    ({**HISTORY, "n_histories": 5}, "n_repeats is given more"),
])
def test_competing_aliases(tmp_path, line, message):
    _refused(tmp_path, message, line)


def test_material_is_declared(tmp_path):  # MF06
    _refused(tmp_path, "material is required", {**STRESS, "material": None})


@pytest.mark.parametrize("curve, message", [  # MF06
    (None, "sn_curve requires"),
    ({"curve": "D"}, "environment is required"),
    ({"environment": "seawater_cp"}, "curve is required"),
])
def test_curve_basis_is_declared(tmp_path, curve, message):
    _refused(tmp_path, message, sn_curve=curve)


def test_packaged_settings_supply_no_verdict_basis(tmp_path):  # MF07
    packaged = yaml.safe_load(PACKAGED.read_text(encoding="utf-8"))["mooring_fatigue"]
    assert (packaged["design_life_years"], packaged["dff"], packaged["sn_curve"]) == (None,) * 3
    _refused(tmp_path, "design_life_years is required",
             **{key: packaged[key] for key in ("design_life_years", "dff", "sn_curve")})


def test_misspelled_block_key_is_refused(tmp_path):
    """A misspelled ``dff`` used to be accepted silently beside the real one (#5415)."""
    _refused(tmp_path, r"unknown key\(s\) \['dff_factor'\]", dff_factor=20.0)
