"""#2746 items 4, 5 and 12: atlas query paths that read missing data as a pass."""

from __future__ import annotations

import math
from types import SimpleNamespace

import pytest

from digitalmodel.parametric.generate import Axis, generate_atlas


@pytest.fixture(scope="module")
def rope_atlas(tmp_path_factory):
    from digitalmodel.parametric.build import build_atlas_from_registry

    root = tmp_path_factory.mktemp("atlas")
    return build_atlas_from_registry("synthetic-rope-mooring-fatigue", atlas_root=root)


@pytest.fixture(scope="module")
def pile_atlas():
    return generate_atlas(
        basename="pile_capacity",
        physics="linear",
        response="capacity_kN",
        axes=[
            Axis(name="diameter_m", scale="linear", grid=[0.5, 1.0, 1.5, 2.0, 2.5]),
            Axis(name="embedded_length_m", scale="linear", grid=[10, 20, 30, 40, 50]),
            Axis(name="Su_kpa", scale="linear", grid=[30, 60, 90, 120, 150]),
            Axis(name="sigma_v_kpa", scale="linear", grid=[50, 150, 250, 350, 450]),
        ],
        tolerance=0.10,
    )


_ROPE = {"MBL_kN": 18000.0, "dff": 60.0, "design_life_years": 25.0}


# -- item 4: empty or zero-cycle bins -------------------------------------


def test_empty_bin_list_escalates_instead_of_infinite_life_pass(rope_atlas):
    from digitalmodel.parametric.query import _handle_fatigue_bins

    result = _handle_fatigue_bins(rope_atlas, {**_ROPE, "tension_range_bins": []})
    assert result["in_range"] is False
    assert result["action"] == "escalate"
    assert "empty" in result["reason"]
    assert "screening_status" not in result


@pytest.mark.parametrize("n_cycles", [0, -10.0, None])
def test_bin_without_positive_cycles_escalates(rope_atlas, n_cycles):
    from digitalmodel.parametric.query import _handle_fatigue_bins

    bins = [{"tension_range_kN": 900.0, "n_cycles": 600000},
            {"tension_range_kN": 1800.0, "n_cycles": n_cycles}]
    result = _handle_fatigue_bins(rope_atlas, {**_ROPE, "tension_range_bins": bins})
    assert result["in_range"] is False
    assert result["action"] == "escalate"
    assert "n_cycles" in result["reason"]


def test_fatigue_bins_value_matches_hand_result(rope_atlas):
    """Hand result from the #2744 audit: D = 7.13e-12 + 3.347e-8 = 3.3475e-8,
    life = 25 / D = 7.468e8 yr, dff margin = life / (25 x 60) = 4.98e5."""
    from digitalmodel.parametric.query import _handle_fatigue_bins

    bins = [{"tension_range_kN": 900.0, "n_cycles": 600000},
            {"tension_range_kN": 1800.0, "n_cycles": 250000}]
    result = _handle_fatigue_bins(rope_atlas, {**_ROPE, "tension_range_bins": bins})
    # aD 0.259, m 13.46 (DNV-OS-E301 Table F3): N = aD R^-m, so D_i = n_i R_i^m / aD
    hand_damage = sum(b["n_cycles"] * (b["tension_range_kN"] / 18000.0) ** 13.46 / 0.259
                      for b in bins)
    assert hand_damage == pytest.approx(3.3475e-8, rel=1e-3)
    assert result["total_damage"] == pytest.approx(hand_damage, rel=0.10)
    assert result["value"] == pytest.approx(25.0 / hand_damage, rel=0.10)
    assert result["dff_margin"] == pytest.approx(25.0 / hand_damage / 1500.0, rel=0.10)


# -- item 5: capacity-demand factor of safety ------------------------------


_PILE = {"diameter_m": 1.0, "embedded_length_m": 30.0, "Su_kpa": 60.0,
         "sigma_v_kpa": 150.0, "demand_kN": 2000.0}


def test_capacity_demand_without_factor_of_safety_raises(pile_atlas):
    from digitalmodel.parametric.query import _handle_capacity_demand

    with pytest.raises(ValueError, match="factor_of_safety is required"):
        _handle_capacity_demand(pile_atlas, dict(_PILE))


@pytest.mark.parametrize("fos", [0.0, -2.0, math.nan, math.inf])
def test_capacity_demand_rejects_non_positive_or_non_finite_factor(pile_atlas, fos):
    from digitalmodel.parametric.query import _handle_capacity_demand

    with pytest.raises(ValueError, match="factor_of_safety"):
        _handle_capacity_demand(pile_atlas, {**_PILE, "factor_of_safety": fos})


def test_capacity_demand_echoes_factor_and_applies_it(pile_atlas):
    from digitalmodel.parametric.generate import RESPONSE_FUNCS
    from digitalmodel.parametric.query import _handle_capacity_demand

    result = _handle_capacity_demand(pile_atlas, {**_PILE, "factor_of_safety": 2.0})
    assert result["in_range"] is True
    assert result["factor_of_safety"] == 2.0
    assert result["value"] == pytest.approx(
        2000.0 * 2.0 / result["capacity_kN"], rel=1e-9)
    cap = RESPONSE_FUNCS["pile_capacity"](_PILE)
    assert result["capacity_kN"] == pytest.approx(cap, rel=1e-6)


# -- item 12: mudmat sliding with no capacity ------------------------------


def _stub_capacity(vertical, sliding):
    def stub(**_kwargs):
        return SimpleNamespace(vertical_capacity_kn=vertical, sliding_capacity_kn=sliding)
    return stub


@pytest.mark.parametrize("sliding", [0.0, -5.0])
def test_mudmat_zero_sliding_capacity_is_infinite_utilisation(monkeypatch, sliding):
    import digitalmodel.geotechnical.mudmat as mudmat
    from digitalmodel.parametric.generate import RESPONSE_FUNCS

    monkeypatch.setattr(mudmat, "mudmat_bearing_capacity", _stub_capacity(1.0e5, sliding))
    u = RESPONSE_FUNCS["mudmat_bearing_capacity"](
        {"vertical_load_kN": 1000.0, "undrained_shear_strength_kpa": 20.0})
    assert math.isinf(u)


def test_mudmat_positive_capacity_unchanged(monkeypatch):
    """Applied H is the fixed 200 kN and FoS 2.0: sliding 800 kN -> 200 / 400 = 0.5,
    bearing 10000 kN -> 1000 / 5000 = 0.2; the governing utilisation is 0.5."""
    import digitalmodel.geotechnical.mudmat as mudmat
    from digitalmodel.parametric.generate import RESPONSE_FUNCS

    monkeypatch.setattr(mudmat, "mudmat_bearing_capacity", _stub_capacity(10000.0, 800.0))
    u = RESPONSE_FUNCS["mudmat_bearing_capacity"](
        {"vertical_load_kN": 1000.0, "undrained_shear_strength_kpa": 20.0})
    assert u == pytest.approx(0.5, rel=1e-12)
