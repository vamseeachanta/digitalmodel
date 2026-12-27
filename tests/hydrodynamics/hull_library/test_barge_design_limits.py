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


def test_class_iv_sheer_strake_over_15_mm():
    # ABS Steel Barges 2021, 3-1-2/3 Table 2: class IV, 15 < t <= 20 mm needs grade B.
    est = bs.estimate(bs.BargeInput(110, 24, 7, 5))  # L = 0.96 x 110 = 105.6 m
    assert 15 < est.plates_mm["side"] <= 20
    assert any("sheer strake" in w and "class IV" in w and "grade B" in w for w in est.warnings)
    # Higher strength: the AH36 sides are 14.5 mm, at or below the 15 mm band edge.
    assert bs.estimate(bs.BargeInput(110, 24, 7, 5, grade="AH36")).warnings == []
