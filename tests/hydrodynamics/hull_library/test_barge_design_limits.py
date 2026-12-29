"""Loading, section fit and material checks for indicative barge estimates."""

import numpy as np
import pytest

from digitalmodel.hydrodynamics.hull_library import (
    barge_structure as bs,
    barge_sweep as sw,
)


@pytest.fixture
def weak_promotion():
    """Exercise NumPy 2 scalar promotion on the repository's NumPy 1.26 pin."""
    set_state = getattr(np, "_set_promotion_state", None)
    if set_state is None:
        yield
        return
    original = np._get_promotion_state()
    set_state("weak")
    try:
        yield
    finally:
        set_state(original)


def test_estimate_hull_identity():
    with pytest.raises(ValueError):
        bs.loading_condition(
            bs.BargeInput(40, 9, 3, 2), bs.estimate(bs.BargeInput(40, 12, 3, 2))
        )

    own = bs.BargeInput(40, 9, 3, 2)
    assert bs.loading_condition(own, bs.estimate(own))["gm_m"] == -0.033


def test_design_pressure_limit(tmp_path):
    # 5 kPa over 480 m² carries only 244.73 t at standard gravity.
    with pytest.raises(ValueError, match="deck"):
        sw.run_sweep([40], 12, 3, 2, tmp_path, rao=False, deck_load_kpa=5)


def test_material_screen_after_girder_sizing():
    # ABS Steel Barges 2021, 3-1-2/3 Tables 1-2, L=115.2 m.
    est = bs.estimate(bs.BargeInput(120, 24, 7, 5))
    assert est.plates_mm["bottom"] == 23 and est.plates_mm["deck"] == 20.5
    assert any("class III" in w and "grade B" in w for w in est.warnings)
    assert any("class IV" in w and "grade D" in w for w in est.warnings)


def test_web_alignment():
    # ABS Steel Barges 2021, 3-2-4/3.15. 1000/11.5 > 80, 39 crossings per ring.
    est = bs.estimate(bs.BargeInput(100, 24, 6, 5))
    assert (
        est.part_count["web_stiffeners_by_member"]["bottom_transverse"]["count"]
        == 39 * 33
    )
    assert est.part_count["web_stiffeners"] == 39 * 33
    assert est.part_count["total"] == 2618 + 39 * 33
    # Assumed 100 x 10 mm flat bars, one metre high.
    assert est.weights_t["web_stiffeners"] == round(39 * 33 * 0.1 * 0.01 * 7.85, 2)


@pytest.mark.parametrize("vcg", [False, np.bool_(False), -2, np.inf, np.nan])
def test_cargo_height(vcg):
    inp = bs.BargeInput(40, 9, 3, 2)
    with pytest.raises((ValueError, TypeError)):
        bs.loading_condition(inp, bs.estimate(inp), vcg)


def test_cargo_moment(weak_promotion):
    inp = bs.BargeInput(120, 24, 7, 5)
    est = bs.estimate(inp)
    light = est.lightship_exact_t
    kg = (light * est.steel_kg_exact_m + (14760 - light) * 9) / 14760
    assert round(12.1 - kg, 3) == 4.070
    assert bs.loading_condition(inp, est, np.float16(2))["gm_m"] == round(12.1 - kg, 3)


def test_narrow_box_length(weak_promotion):
    hs = bs.box_hydrostatics_closed_form(np.int8(40), 12, 2)
    assert hs["volume_m3"] == 960
    assert hs["bml_m"] == pytest.approx(1600 / 24)


@pytest.mark.parametrize("draft", [True, 0, -1, np.nan])
def test_box_draft(draft):
    with pytest.raises((TypeError, ValueError)):
        bs.box_hydrostatics_closed_form(40, 12, draft)


def test_lightship_lower_bound(weak_promotion):
    ref = dict(
        name="box",
        type="box",
        source="synthetic",
        length_m=50,
        beam_m=12,
        depth_m=3,
        draft_m=2,
        lightship_t=np.float16(176.5),
    )
    rows, summary = sw.weight_check([ref])
    assert 176.5 < 0.9 * 196.1414735616
    assert not summary["all_within_band"] and not rows[0]["within_band"]


def test_opposing_transverses():
    # 1500 + 11.5 + 725 + 10.5 = 2247 mm within a 2000 mm hull is impossible.
    with pytest.raises(ValueError, match="overlap"):
        bs.estimate(bs.BargeInput(40, 12, 2, 1.5, n_long_bulkheads=0))


@pytest.mark.parametrize("dims, side_mm", [
    ((110, 24, 7, 5), 16.0),
    ((110, 28, 7, 5), 16.5),
    ((121.92, 30.48, 7.62, 5.97), 20.0),
])
def test_class_iv_sheer_strake_over_15_mm(dims, side_mm):
    # ABS Steel Barges 2021, 3-1-2/3 Tables 1-2: class IV, 15 < t <= 20 mm needs grade B.
    est = bs.estimate(bs.BargeInput(*dims))
    assert est.plates_mm["side"] == side_mm
    assert any("sheer strake" in w and "class IV" in w and "grade B" in w for w in est.warnings)
    assert not any("class III" in w and "deck" in w for w in est.warnings)


def test_thin_ah36_sheer_strake():
    # Higher strength: the AH36 sides are 14.5 mm, at or below the 15 mm band edge.
    assert bs.estimate(bs.BargeInput(110, 24, 7, 5, grade="AH36")).warnings == []


def test_web_flange_parallel_stiffener():
    # ABS Steel Barges 2021, 3-2-4/3.15: depth/thickness 2375/11.5 = 206.5 > 200, so one
    # stiffener parallel to the flange per ring is added to the 24 x 24 aligned bars.
    est = bs.estimate(bs.BargeInput(70, 19, 5, 3, n_long_bulkheads=0,
                                    longitudinal_spacing_mm=760))
    bottom = est.part_count["web_stiffeners_by_member"]["bottom_transverse"]
    assert bottom["length_mm"] == 2375 and bottom["count"] == 24 * 24
    assert bottom["flange_parallel"] == {"count": 24, "section_mm": [100, 10], "length_mm": 19000.0}
    assert "flange_parallel" not in est.part_count["web_stiffeners_by_member"]["deck_transverse"]
    assert est.part_count["web_stiffeners"] == 1176
    assert est.part_count["total"] == 2160
    # 576 x 2.375 m + 576 x 1.225 m + 24 x 19 m of 100 x 10 mm flat bar at 7.85 t/m3.
    assert est.weights_t["web_stiffeners"] == round((576 * 2.375 + 576 * 1.225 + 24 * 19) * 0.001 * 7.85, 2)


@pytest.mark.parametrize("field, value", [
    ("length_m", np.timedelta64(70, "D")), ("length_m", True), ("length_m", np.bool_(True)),
    ("length_m", None), ("length_m", np.nan), ("length_m", 70 + 0j), ("length_m", "70"),
    ("length_m", np.ma.masked), ("length_m", np.datetime64("2026")),
    ("n_long_bulkheads", np.timedelta64(1)), ("n_long_bulkheads", np.bool_(True)),
    ("n_long_bulkheads", 1.0), ("n_long_bulkheads", np.nan), ("deck_load_kpa", np.nan),
])
def test_barge_input_refuses(field, value):
    args = dict(length_m=70, beam_m=19, depth_m=5, draft_m=3)
    args[field] = value
    with pytest.raises(ValueError):
        bs.estimate(bs.BargeInput(**args))


def test_barge_input_numpy_integers():
    est = bs.estimate(bs.BargeInput(np.int32(70), np.int64(19), np.float32(5), np.int32(3),
                                    n_long_bulkheads=np.int32(0), longitudinal_spacing_mm=np.int32(760)))
    assert est.part_count["total"] == 2160 and est.inputs["n_long_bulkheads"] == 0
