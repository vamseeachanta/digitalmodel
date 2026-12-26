"""Offline lifting-lug workflow checks without the solver-importing engine."""

import json
from pathlib import Path

import pytest
import yaml

from digitalmodel.lifting_lug.workflow import design_load_kn, lug_checks, router


def test_lifting_lug_example_workflow(tmp_path):
    example = Path(__file__).resolve().parents[2] / "examples/workflows/lifting-lug-design/input.yml"
    cfg = yaml.safe_load(example.read_text())
    load = cfg["lifting_lug"]["load"]
    assert load["num_slings"] == 2
    assert load["skew_load_factor"] == 1.1
    assert "DNVGL-ST-E273" in load["skew_load_factor_source"]
    assert "April 2016" in load["skew_load_factor_source"]
    assert "3.5.5" in load["skew_load_factor_source"]
    cfg["lifting_lug"]["outputs"]["directory"] = str(tmp_path)
    result = router(cfg)["lifting_lug"]
    # P = 420 kN (already the most-loaded leg's static tension) * 2 * 1.1 * 1.3.
    assert result["design_load_kN"] == pytest.approx(1201.2)
    assert result["governing_check"] == "shear_tearout"
    assert result["governing_utilization"] == pytest.approx(1.51056338)
    assert result["screening_status"] == "fail"
    summary = json.loads(Path(result["summary_json"]).read_text())
    assert summary["load"] == load
    assert summary["design_load_kN"] == result["design_load_kN"]


def test_lifting_lug_hand_calculation():
    p = design_load_kn(420, 2, 1.1, 1.0)
    checks = {c.name: c for c in lug_checks(p, 40, 75, 80, 110, 355)}
    assert p == pytest.approx(924)
    assert checks["pin_bearing"].demand_mpa == pytest.approx(924000 / (75 * 40))
    assert checks["net_tension"].demand_mpa == pytest.approx(924000 / (2 * 40 * 64))
    assert checks["shear_tearout"].utilization == pytest.approx(165 / (0.4 * 355))


def _example_config(tmp_path):
    path = Path(__file__).resolve().parents[2] / "examples/workflows/lifting-lug-design/input.yml"
    cfg = yaml.safe_load(path.read_text())
    cfg["lifting_lug"]["outputs"]["directory"] = str(tmp_path)
    return cfg


def test_omitted_skew_factor_is_an_error(tmp_path):
    cfg = _example_config(tmp_path)
    del cfg["lifting_lug"]["load"]["skew_load_factor"]
    with pytest.raises(ValueError, match="skew_load_factor.*required"):
        router(cfg)
    assert not (tmp_path / "lifting_lug_summary.json").exists()


@pytest.mark.parametrize("legs,minimum", [(2, 1.1), (3, 1.1), (4, 1.33)])
def test_leg_count_floor_blocks_even_a_strong_lug(tmp_path, legs, minimum):
    cfg = _example_config(tmp_path)
    load = cfg["lifting_lug"]["load"]
    load.update(num_slings=legs, skew_load_factor=1.1 if legs == 4 else 1.0,
                static_load_kN=1.0, consequence_factor=1.0)
    result = router(cfg)["lifting_lug"]
    # DNVGL-ST-E273, April 2016, §3.5.5: P = P_static * DAF * SKL.
    assert result["design_load_kN"] == pytest.approx(2 * minimum)
    assert all(check["passes"] for check in result["checks"])
    assert result["skew_load_factor_input"] == load["skew_load_factor"]
    assert result["skew_load_factor"] == minimum
    assert result["skew_load_factor_below_minimum"] is True
    assert result["screening_status"] == "fail"
    summary = json.loads(Path(result["summary_json"]).read_text())
    assert summary["skew_load_factor"] == minimum
    assert summary["skew_load_factor_below_minimum"] is True


@pytest.mark.parametrize("factor", [float("nan"), float("inf"), 0.9])
def test_invalid_skew_factor_fails_closed(tmp_path, factor):
    cfg = _example_config(tmp_path)
    cfg["lifting_lug"]["load"]["skew_load_factor"] = factor
    with pytest.raises(ValueError, match="skew_load_factor"):
        router(cfg)


@pytest.mark.parametrize("legs", [0, 5, 4.0, True, "4"])
def test_unsupported_leg_count_fails_closed(tmp_path, legs):
    cfg = _example_config(tmp_path)
    cfg["lifting_lug"]["load"]["num_slings"] = legs
    with pytest.raises(ValueError, match="num_slings"):
        router(cfg)


def test_lifting_lug_atlas_query_has_current_basis(tmp_path):
    from digitalmodel.parametric.query import router as query_router
    example = Path(__file__).resolve().parents[2] / "examples/workflows/lifting-lug-atlas-query/input.yml"
    cfg = yaml.safe_load(example.read_text())
    cfg["parametric_query"]["output_dir"] = str(tmp_path)
    result = query_router(cfg)["parametric_query"]["result"]
    assert result["in_range"] is True
    assert result["response"] == "utilisation"
    assert result["screening_status"] == "pass"
    assert 0 < result["value"] < 1


# #6865: a 40 mm main plate (R 110 mm) with two 20 mm cheek plates (R 80 mm),
# 80 mm hole (r 40 mm), P 924 kN. Each plate over its own radius:
# A = 2 * (40 * (110 - 40) + 2 * 20 * (80 - 40)) = 8800 mm2, so
# tau = 924000 / 8800 = 105.0 MPa. Counting the cheeks at R gives 11200 mm2, 82.5 MPa.
def _cheek_config(tmp_path, cheek_radius=80.0):
    cfg = _example_config(tmp_path)
    cfg["lifting_lug"]["lug"].update(plate_thickness_mm=40.0, cheek_plate_thickness_mm=20.0)
    if cheek_radius is not None:
        cfg["lifting_lug"]["lug"]["cheek_plate_radius_mm"] = cheek_radius
    # 420 kN * 2.0 * 1.1 * 1.0 = 924 kN.
    cfg["lifting_lug"]["load"].update(static_load_kN=420.0, dynamic_amplification_factor=2.0,
                                      skew_load_factor=1.1, consequence_factor=1.0)
    return cfg


def test_router_counts_cheek_plates_over_their_own_radius_6865(tmp_path):
    result = router(_cheek_config(tmp_path))["lifting_lug"]
    checks = {c["name"]: c for c in result["checks"]}
    assert result["design_load_kN"] == pytest.approx(924.0)
    assert checks["shear_tearout"]["demand_mpa"] == pytest.approx(105.0, rel=1e-12)
    assert checks["shear_tearout"]["utilization"] == pytest.approx(105.0 / (0.4 * 355.0), rel=1e-12)
    # D3 caps the main ligament at 64 mm. Each cheek has 40 mm.
    assert checks["net_tension"]["demand_mpa"] == pytest.approx(924000 / 8320, rel=1e-12)
    assert checks["pin_bearing"]["demand_mpa"] == pytest.approx(924000.0 / (75.0 * 80.0), rel=1e-12)


def test_equal_radii_and_missing_cheek_radius_are_unchanged_6865(tmp_path):
    plain = lug_checks(924.0, 80.0, 75.0, 80.0, 110.0, 355.0)
    equal = lug_checks(924.0, 80.0, 75.0, 80.0, 110.0, 355.0,
                       cheek_thickness_mm=20.0, cheek_radius_mm=110.0)
    assert [c.demand_mpa for c in equal] == [c.demand_mpa for c in plain]
    assert plain[2].demand_mpa == pytest.approx(924000.0 / 11200.0, rel=1e-12)  # 82.5 MPa
    result = router(_cheek_config(tmp_path, cheek_radius=None))["lifting_lug"]
    assert result["checks"][2]["demand_mpa"] == pytest.approx(82.5, rel=1e-12)
    assert any("cheek_plate_radius_mm" in w for w in result["warnings"])


def test_lug_checks_accepts_numpy_numbers_6865():
    import numpy as np

    checks = lug_checks(np.int32(924), np.int64(80), np.float32(75.0), np.int32(80),
                        np.int32(110), np.int32(355), cheek_thickness_mm=np.int32(20),
                        cheek_radius_mm=np.int64(80))
    assert checks[2].demand_mpa == pytest.approx(105.0, rel=1e-12)


_LUG_ARGS = {"design_load_kn": 924.0, "total_thickness_mm": 80.0, "pin_diameter_mm": 75.0,
             "hole_diameter_mm": 80.0, "outer_radius_mm": 110.0, "yield_strength_mpa": 355.0}
_CHEEK_ARGS = {"cheek_thickness_mm": 20.0, "cheek_radius_mm": 80.0}


def _bad_values():
    import datetime

    import numpy as np

    return [True, np.bool_(False), float("nan"), float("inf"), None, "80", 80 + 0j,
            datetime.timedelta(seconds=80), np.timedelta64(80, "s"), np.datetime64("2026-01-01"),
            np.ma.masked]


@pytest.mark.parametrize("name", [*_LUG_ARGS, *_CHEEK_ARGS])
def test_lug_checks_refuses_non_real_inputs_6865(name):
    # The base arguments are probed without the cheek keywords, so the unfixed
    # signature cannot fail them by accident; the message must start with the name.
    args = {**_LUG_ARGS, **(_CHEEK_ARGS if name in _CHEEK_ARGS else {})}
    for bad in _bad_values():
        if name == "cheek_radius_mm" and bad is None:
            continue  # None means the cheek plates reach the outer radius
        with pytest.raises((TypeError, ValueError), match=f"^{name} must"):
            lug_checks(**{**args, name: bad})


@pytest.mark.parametrize("change, match", [
    ({"cheek_radius_mm": 40.0}, "cheek_radius_mm"),  # no ligament beyond the 40 mm hole radius
    ({"cheek_radius_mm": 120.0}, "cheek_radius_mm"),  # larger than the main plate
    ({"cheek_thickness_mm": 40.0}, "cheek_thickness_mm"),  # leaves no main plate
    ({"cheek_thickness_mm": -1.0}, "cheek_thickness_mm"),
    ({"design_load_kn": -1.0}, "design_load_kn"),
])
def test_lug_checks_refuses_impossible_cheek_geometry_6865(change, match):
    with pytest.raises(ValueError, match=f"^{match} must"):
        lug_checks(**{**_LUG_ARGS, **_CHEEK_ARGS, **change})


def test_aisc_1989_d3_effective_net_section():
    net = lug_checks(286, 20, 50, 52, 90, 355)[1]
    assert net.demand_mpa == pytest.approx(286000 / (2 * 20 * 41.6))
    assert net.allowable_mpa == pytest.approx(159.75)
    assert not net.passes


def test_consequence_factor_required_by_direct_call():
    with pytest.raises(TypeError):
        design_load_kn(200, 1.2, 1.1)
    assert design_load_kn(200, 1.2, 1.1, 1.3) == pytest.approx(343.2)


@pytest.mark.parametrize("daf", [.8, 0, False, "", float("nan")])
def test_invalid_amplification_does_not_default(tmp_path, daf):
    cfg = _example_config(tmp_path)
    cfg["lifting_lug"]["load"]["dynamic_amplification_factor"] = daf
    with pytest.raises((TypeError, ValueError)):
        router(cfg)


def test_lug_rejects_boolean_static_load(tmp_path):
    cfg = _example_config(tmp_path)
    cfg["lifting_lug"]["load"]["static_load_kN"] = True
    with pytest.raises((TypeError, ValueError)):
        router(cfg)


def test_nonfinite_design_factor():
    with pytest.raises(ValueError):
        design_load_kn(100, float("nan"), 1, 1.3)


def test_summary_preserves_lug_input(tmp_path):
    cfg = _example_config(tmp_path)
    source = tmp_path / "input.json"
    cfg["_config_file_path"] = str(source)
    cfg["lifting_lug"]["outputs"]["summary_json"] = source.name
    source.write_text("original")
    with pytest.raises(ValueError):
        router(cfg)
    assert source.read_text() == "original"
