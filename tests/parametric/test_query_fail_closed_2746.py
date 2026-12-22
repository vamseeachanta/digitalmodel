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
def mooring_atlas():
    return generate_atlas(
        basename="mooring_fatigue",
        physics="log_log",
        response="damage",
        axes=[
            Axis(name="tension_range_kN", scale="log", grid=[150, 200, 250, 300, 350, 400]),
            Axis(name="n_cycles", scale="log", grid=[1e4, 1e5, 1e6]),
            Axis(name="area_mm2", scale="log", grid=[4000, 5000, 6000, 7000, 8000]),
            Axis(name="sn_curve", values=["D", "F"]),
        ],
        response_kwargs={"environment": "seawater_cp"},
        tolerance=0.10,
    )


@pytest.fixture(scope="module")
def anchor_atlas():
    return generate_atlas(
        basename="anchor_capacity",
        physics="linear",
        response="capacity_kN",
        axes=[
            Axis(name="diameter_m", scale="linear", grid=[3.0, 4.0, 5.0, 6.0, 7.0]),
            Axis(name="length_m", scale="linear", grid=[10.0, 15.0, 20.0, 25.0, 30.0]),
            Axis(name="su_kpa", scale="linear", grid=[10.0, 20.0, 30.0, 40.0, 50.0]),
        ],
        tolerance=0.10,
    )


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
    """Hand result from the #2744 audit (aD 0.259, m 13.46; N = aD R^-m, so
    D_i = n_i R_i^m / aD with R = range / MBL):

    bin 1: 6e5 x (900/18000)^13.46 / 0.259 = 7.1283291e-12
    bin 2: 2.5e5 x (1800/18000)^13.46 / 0.259 = 3.3468808e-8
    D = 3.34759363e-8; life = 25 / D = 7.46805e8 yr; margin = 1 / (60 D) = 4.97870e5.

    The atlas holdout error is about 1e-14, so the values are pinned to 1e-9 with
    abs=0, and each bin is checked on its own: a lost bin is caught.
    """
    from digitalmodel.parametric.query import _HANDLERS

    handler = _HANDLERS["synthetic_rope_mooring_fatigue"]
    one = handler(rope_atlas, {**_ROPE, "tension_range_bins": [
        {"tension_range_kN": 900.0, "n_cycles": 600000}]})
    two = handler(rope_atlas, {**_ROPE, "tension_range_bins": [
        {"tension_range_kN": 1800.0, "n_cycles": 250000}]})
    both = handler(rope_atlas, {**_ROPE, "tension_range_bins": [
        {"tension_range_kN": 900.0, "n_cycles": 600000},
        {"tension_range_kN": 1800.0, "n_cycles": 250000}]})
    assert one["total_damage"] == pytest.approx(7.1283291e-12, rel=1e-7, abs=0.0)
    assert two["total_damage"] == pytest.approx(3.3468808e-8, rel=1e-7, abs=0.0)
    assert both["total_damage"] == pytest.approx(3.34759363e-8, rel=1e-8, abs=0.0)
    assert both["total_damage"] == pytest.approx(
        one["total_damage"] + two["total_damage"], rel=1e-9, abs=0.0)
    assert both["value"] == pytest.approx(25.0 / 3.34759363e-8, rel=1e-8, abs=0.0)
    assert both["dff_margin"] == pytest.approx(1.0 / (60.0 * 3.34759363e-8), rel=1e-8, abs=0.0)
    assert both["screening_status"] == "pass"
    assert both["screening_scope"] == "fatigue only"


# -- item 4 (review round 2): missing or malformed loads, both forms --------


_MOORING = {"area_mm2": 5000.0, "sn_curve": "D", "dff": 3.0, "design_life_years": 25.0}
_MALFORMED_LOADS = {
    "no-load-fields": {},
    "scalar-null-range": {"tension_range_kN": None, "n_cycles": 1.0e5},
    "scalar-null-cycles": {"tension_range_kN": 300.0, "n_cycles": None},
    "scalar-missing-cycles": {"tension_range_kN": 300.0},
    "scalar-missing-range": {"n_cycles": 1.0e5},
    "scalar-bad-cycles": {"tension_range_kN": 300.0, "n_cycles": "bad"},
    "scalar-bool-cycles": {"tension_range_kN": 300.0, "n_cycles": True},
    "bins-null": {"tension_range_bins": None},
    "bins-empty": {"tension_range_bins": []},
    "bins-not-list": {"tension_range_bins": {"tension_range_kN": 300.0, "n_cycles": 1e5}},
    "bin-not-mapping": {"tension_range_bins": [300.0]},
    "bin-bad-cycles": {"tension_range_bins": [{"tension_range_kN": 300.0, "n_cycles": "bad"}]},
    "bin-nan-cycles": {"tension_range_bins": [{"tension_range_kN": 300.0, "n_cycles": math.nan}]},
    "bin-missing-range": {"tension_range_bins": [{"n_cycles": 1.0e5}]},
    "bin-bad-range": {"tension_range_bins": [{"tension_range_kN": "x", "n_cycles": 1.0e5}]},
    # Review round 3, item 2: a YAML integer of 401 digits overflows float().
    "scalar-overflow-range": {"tension_range_kN": 10**400, "n_cycles": 1.0e5},
    "scalar-overflow-cycles": {"tension_range_kN": 300.0, "n_cycles": 10**400},
    "bin-overflow-range": {"tension_range_bins": [{"tension_range_kN": 10**400, "n_cycles": 1.0e5}]},
    "bin-overflow-cycles": {"tension_range_bins": [{"tension_range_kN": 300.0, "n_cycles": 10**400}]},
}


@pytest.mark.parametrize("loads", list(_MALFORMED_LOADS.values()), ids=list(_MALFORMED_LOADS))
@pytest.mark.parametrize("basename", ["synthetic_rope_mooring_fatigue", "mooring_fatigue"])
def test_missing_or_malformed_loads_escalate_through_registered_handler(
        rope_atlas, mooring_atlas, basename, loads):
    """Missing, null or malformed loads escalate with no status, in either form.

    The bin-list form with ``"tension_range_bins": None`` falls back to the scalar
    fields, which are absent, so it escalates the same way.
    """
    from digitalmodel.parametric.query import _HANDLERS

    atlas, slice_ = ((rope_atlas, _ROPE) if basename == "synthetic_rope_mooring_fatigue"
                     else (mooring_atlas, _MOORING))
    result = _HANDLERS[basename](atlas, {**slice_, **loads})
    assert result["in_range"] is False
    assert result["action"] == "escalate"
    assert result["value"] is None
    assert "screening_status" not in result
    assert "screening_scope" not in result


@pytest.mark.parametrize("basename", ["synthetic_rope_mooring_fatigue", "mooring_fatigue"])
def test_valid_scalar_query_is_preserved(rope_atlas, mooring_atlas, basename):
    """The scalar form still works and equals the one-bin list form."""
    from digitalmodel.parametric.query import _HANDLERS

    if basename == "synthetic_rope_mooring_fatigue":
        atlas, slice_, rng, n = rope_atlas, _ROPE, 1800.0, 250000.0
    else:
        atlas, slice_, rng, n = mooring_atlas, _MOORING, 300.0, 1.0e5
    handler = _HANDLERS[basename]
    scalar = handler(atlas, {**slice_, "tension_range_kN": rng, "n_cycles": n})
    listed = handler(atlas, {**slice_, "tension_range_bins": [
        {"tension_range_kN": rng, "n_cycles": n}]})
    assert scalar["in_range"] is True
    assert scalar["screening_status"] in {"pass", "fail"}
    assert scalar["total_damage"] == pytest.approx(listed["total_damage"], rel=1e-12, abs=0.0)
    if basename == "synthetic_rope_mooring_fatigue":
        assert scalar["total_damage"] == pytest.approx(3.3468808e-8, rel=1e-7, abs=0.0)


# -- review round 3, item 1: a direct or bin-level field must not override the load --


@pytest.fixture(scope="module", params=["published", "registry-built"])
def chain_atlas(request, tmp_path_factory):
    """The mooring atlas as served (``atlases/mooring_fatigue`` default) and as rebuilt
    from the registry: stress is a derived axis, tension x 1,000 / area."""
    if request.param == "published":
        from digitalmodel.parametric.atlas import Atlas
        from digitalmodel.parametric.query import DEFAULT_ATLAS_ROOT

        return Atlas.load(DEFAULT_ATLAS_ROOT, "mooring_fatigue")
    from digitalmodel.parametric.build import build_atlas_from_registry

    return build_atlas_from_registry(
        "mooring-fatigue", atlas_root=tmp_path_factory.mktemp("mooring"))


# Hand values, repository curve DNVGL-OS-E301:studless_chain (m 3, intercept 6.0e10):
# stress = 320 x 1,000 / 8,000 = 40 MPa; D = 1e6 x 40^3 / 6e10 = 1.0666667;
# life = 25 / D = 23.4375 yr; margin = 23.4375 / (25 x 5) = 0.1875, a fail.
# A direct 11 MPa would give D = 1e6 x 11^3 / 6e10 = 0.0221833 and margin 9.01578, a pass.
_CHAIN = {"area_mm2": 8000.0, "sn_curve": "DNVGL-OS-E301:studless_chain",
          "dff": 5.0, "design_life_years": 25.0}
_CHAIN_LOAD = {"tension_range_kN": 320.0, "n_cycles": 1.0e6}
_CHAIN_D = 1.0e6 * 40.0**3 / 6.0e10


@pytest.mark.parametrize("form", ["scalar", "list"])
def test_chain_counterexample_fails_on_the_validated_load(chain_atlas, form):
    from digitalmodel.parametric.query import _HANDLERS

    point = ({**_CHAIN, **_CHAIN_LOAD} if form == "scalar"
             else {**_CHAIN, "tension_range_bins": [dict(_CHAIN_LOAD)]})
    result = _HANDLERS["mooring_fatigue"](chain_atlas, point)
    assert result["in_range"] is True
    assert result["total_damage"] == pytest.approx(_CHAIN_D, rel=1e-9, abs=0.0)
    assert result["dff_margin"] == pytest.approx(0.1875, rel=1e-9, abs=0.0)
    assert result["screening_status"] == "fail"


_CONFLICTS = {
    "point-stress-scalar": {**_CHAIN, **_CHAIN_LOAD, "stress_MPa": 11.0},
    "point-stress-list": {**_CHAIN, "stress_MPa": 11.0,
                          "tension_range_bins": [dict(_CHAIN_LOAD)]},
    "bin-stress": {**_CHAIN, "tension_range_bins": [{**_CHAIN_LOAD, "stress_MPa": 11.0}]},
    # 320 x 1,000 / 29,090.9 = 11.0 MPa: a bin-level area would also turn the fail into a pass.
    "bin-area": {**_CHAIN, "tension_range_bins": [{**_CHAIN_LOAD, "area_mm2": 29090.9}]},
    "bin-curve": {**_CHAIN, "tension_range_bins": [
        {**_CHAIN_LOAD, "sn_curve": "DNVGL-OS-E301:stud_chain"}]},
}


@pytest.mark.parametrize("point", list(_CONFLICTS.values()), ids=list(_CONFLICTS))
def test_conflicting_load_fields_escalate(chain_atlas, point):
    """Before this fix a direct ``stress_MPa: 11`` won over the derived 40 MPa and
    returned margin 9.01578 and a pass. Now the query escalates with no status."""
    from digitalmodel.parametric.query import _HANDLERS

    result = _HANDLERS["mooring_fatigue"](chain_atlas, point)
    assert result["in_range"] is False
    assert result["action"] == "escalate"
    assert result["value"] is None
    assert "screening_status" not in result


def test_rope_bin_level_mbl_escalates(rope_atlas):
    from digitalmodel.parametric.query import _HANDLERS

    result = _HANDLERS["synthetic_rope_mooring_fatigue"](rope_atlas, {**_ROPE, "tension_range_bins": [
        {"tension_range_kN": 1800.0, "n_cycles": 250000, "MBL_kN": 30000.0}]})
    assert result["in_range"] is False
    assert "MBL_kN" in result["reason"]
    assert "screening_status" not in result
    assert "screening_scope" not in result


def test_non_atlas_bin_field_is_ignored(chain_atlas):
    """A label is not an atlas input, so it neither escalates nor changes the result."""
    from digitalmodel.parametric.query import _HANDLERS

    result = _HANDLERS["mooring_fatigue"](chain_atlas, {**_CHAIN, "tension_range_bins": [
        {**_CHAIN_LOAD, "label": "storm"}]})
    assert result["in_range"] is True
    assert result["total_damage"] == pytest.approx(_CHAIN_D, rel=1e-9, abs=0.0)
    assert result["screening_status"] == "fail"


# -- item 5: capacity-demand factor of safety ------------------------------


_PILE = {"diameter_m": 1.0, "embedded_length_m": 30.0, "Su_kpa": 60.0,
         "sigma_v_kpa": 150.0, "demand_kN": 2000.0}
_ANCHOR = {"diameter_m": 5.0, "length_m": 20.0, "su_kpa": 30.0, "demand_kN": 5000.0}

# Hand capacities, independent of the production functions.
# Pile, API RP 2GEO alpha method, open-tip lower bound: psi = 60/150 = 0.4,
# alpha = 0.5 psi^-0.5 = 0.790569; shaft = alpha x 60 x pi x 1.0 x 30 = 4,470.5647 kN;
# tip = 9 x 60 x pi x 0.5^2 = 424.1150 kN; total 4,894.6797 kN.
PILE_CAPACITY_KN = 4894.679728
# Suction anchor, alpha 0.65, Nc 9: skin = 0.65 x 30 x pi x 5 x 20 = 6,126.1057 kN;
# reverse end bearing = 9 x 30 x pi x 2.5^2 = 5,301.4376 kN; plug uplift governs at
# 11,427.5433 kN.
ANCHOR_CAPACITY_KN = 11427.543277


def _capacity_case(request, basename):
    if basename == "pile_capacity":
        return request.getfixturevalue("pile_atlas"), _PILE
    return request.getfixturevalue("anchor_atlas"), _ANCHOR


@pytest.mark.parametrize("basename", ["pile_capacity", "anchor_capacity"])
@pytest.mark.parametrize("fos, match", [
    ("missing", "factor_of_safety is required"),
    (None, "factor_of_safety is required"),
    (True, "positive finite number"),
    (False, "positive finite number"),
    ("bad", "positive finite number"),
    ([2.0], "positive finite number"),
    (0.0, "positive finite number"),
    (-1.5, "positive finite number"),
    (math.nan, "positive finite number"),
    (math.inf, "positive finite number"),
    (10**400, "positive finite number"),
], ids=["missing", "null", "true", "false", "text", "list", "zero", "negative", "nan", "inf",
        "overflow"])
def test_capacity_demand_factor_guard(request, basename, fos, match):
    """A Boolean is refused before conversion: YAML ``true`` would read as 1.0."""
    from digitalmodel.parametric.query import _HANDLERS

    atlas, point = _capacity_case(request, basename)
    point = dict(point)
    if fos != "missing":
        point["factor_of_safety"] = fos
    with pytest.raises(ValueError, match=match):
        _HANDLERS[basename](atlas, point)


def test_true_factor_no_longer_passes_a_failing_pile(pile_atlas):
    """Review case: 3,000 kN on 4,894.6797 kN. ``true`` gave 0.61291 and a pass;
    the required 2.0 gives 3,000 x 2 / 4,894.6797 = 1.22582, a fail."""
    from digitalmodel.parametric.query import _HANDLERS

    handler = _HANDLERS["pile_capacity"]
    with pytest.raises(ValueError, match="positive finite number"):
        handler(pile_atlas, {**_PILE, "demand_kN": 3000.0, "factor_of_safety": True})
    result = handler(pile_atlas, {**_PILE, "demand_kN": 3000.0, "factor_of_safety": 2.0})
    assert result["value"] == pytest.approx(3000.0 * 2.0 / PILE_CAPACITY_KN, rel=1e-6)
    assert result["value"] == pytest.approx(1.225820, abs=1e-6)
    assert result["screening_status"] == "fail"


@pytest.mark.parametrize("basename, fos, expected, capacity", [
    ("pile_capacity", 2.0, 2000.0 * 2.0 / PILE_CAPACITY_KN, PILE_CAPACITY_KN),
    ("pile_capacity", "2.0", 2000.0 * 2.0 / PILE_CAPACITY_KN, PILE_CAPACITY_KN),
    ("anchor_capacity", 1.5, 5000.0 * 1.5 / ANCHOR_CAPACITY_KN, ANCHOR_CAPACITY_KN),
], ids=["pile-2.0", "pile-text-2.0", "anchor-1.5"])
def test_capacity_demand_valid_factor_hand_values(request, basename, fos, expected, capacity):
    """Pile 2,000 x 2 / 4,894.6797 = 0.817214; anchor 5,000 x 1.5 / 11,427.5433 = 0.656310."""
    from digitalmodel.parametric.query import _HANDLERS

    atlas, point = _capacity_case(request, basename)
    result = _HANDLERS[basename](atlas, {**point, "factor_of_safety": fos})
    assert result["in_range"] is True
    assert result["factor_of_safety"] == float(fos)
    assert result["capacity_kN"] == pytest.approx(capacity, rel=1e-6)
    assert result["value"] == pytest.approx(expected, rel=1e-6)
    assert result["screening_status"] == "pass"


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
