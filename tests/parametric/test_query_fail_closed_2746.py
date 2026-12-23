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

    The atlas holdout error is about 1e-14. With abs=0 the relative tolerances are
    1e-7 per bin (the hand figures carry 8 digits), 1e-8 for the total, life and
    margin, and 1e-9 for additivity; each bin is checked on its own, so a lost bin
    is caught.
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


# -- review round 4, item 1: one load form; positive range and area ----------


# The review's bin: 88 x 1,000 / 8,000 = 11 MPa, D = 1e6 x 11^3 / 6e10 = 0.02218333,
# margin 9.01578, a pass. 11 MPa is the published grid's lower edge, where the CI
# interpolation returns NaN (it escalates), so the control case below uses 12 MPa.
_CHAIN_PASS_BIN = {"tension_range_kN": 88.0, "n_cycles": 1.0e6}


def test_chain_pass_bin_alone_is_a_pass(chain_atlas):
    """A light bin on its own is a valid pass, so the escalations below are the guard.

    96 x 1,000 / 8,000 = 12 MPa: D = 1e6 x 12^3 / 6e10 = 0.0288; life 25 / D =
    868.0556 yr; margin 868.0556 / 125 = 6.944444, a pass.
    """
    from digitalmodel.parametric.query import _HANDLERS

    result = _HANDLERS["mooring_fatigue"](chain_atlas, {
        **_CHAIN, "tension_range_bins": [{"tension_range_kN": 96.0, "n_cycles": 1.0e6}]})
    assert result["in_range"] is True, result.get("reason")
    assert result["total_damage"] == pytest.approx(0.0288, rel=1e-9, abs=0.0)
    assert result["dff_margin"] == pytest.approx(25.0 / 0.0288 / 125.0, rel=1e-9)
    assert result["screening_status"] == "pass"


@pytest.mark.parametrize("basename", ["synthetic_rope_mooring_fatigue", "mooring_fatigue"])
def test_scalar_load_and_bin_list_together_escalate(rope_atlas, chain_atlas, basename):
    """Before this fix the list silently dropped the failing scalar 320 kN load (margin
    0.1875) and the 88 kN bin returned margin 9.01578, a pass."""
    from digitalmodel.parametric.query import _HANDLERS

    if basename == "mooring_fatigue":
        atlas = chain_atlas
        point = {**_CHAIN, **_CHAIN_LOAD, "tension_range_bins": [dict(_CHAIN_PASS_BIN)]}
    else:
        atlas = rope_atlas
        point = {**_ROPE, "tension_range_kN": 1800.0, "n_cycles": 250000.0,
                 "tension_range_bins": [{"tension_range_kN": 900.0, "n_cycles": 600000.0}]}
    result = _HANDLERS[basename](atlas, point)
    assert result["in_range"] is False
    assert result["action"] == "escalate"
    assert result["value"] is None
    assert "one load form" in result["reason"]
    assert "screening_status" not in result


@pytest.mark.parametrize("form", ["scalar", "list"])
@pytest.mark.parametrize("load, area", [
    (-88.0, -8000.0),          # the signs cancel to +11 MPa: the review case
    (-88.0, 8000.0),
    (88.0, -8000.0),
    (88.0, 0.0),
    (88.0, math.nan),
    (88.0, math.inf),
    (88.0, True),
    (0.0, 8000.0),
], ids=["both-negative", "negative-range", "negative-area", "zero-area", "nan-area",
        "inf-area", "bool-area", "zero-range"])
def test_non_positive_range_or_area_escalates(chain_atlas, form, load, area):
    from digitalmodel.parametric.query import _HANDLERS

    load_case = {"tension_range_kN": load, "n_cycles": 1.0e6}
    slice_ = {**_CHAIN, "area_mm2": area}
    point = ({**slice_, **load_case} if form == "scalar"
             else {**slice_, "tension_range_bins": [load_case]})
    result = _HANDLERS["mooring_fatigue"](chain_atlas, point)
    assert result["in_range"] is False
    assert result["action"] == "escalate"
    assert result["value"] is None
    assert "screening_status" not in result


@pytest.mark.parametrize("form", ["scalar", "list"])
def test_rope_negative_range_and_mbl_escalate(rope_atlas, form):
    from digitalmodel.parametric.query import _HANDLERS

    load_case = {"tension_range_kN": -1800.0, "n_cycles": 250000.0}
    slice_ = {**_ROPE, "MBL_kN": -18000.0}
    point = ({**slice_, **load_case} if form == "scalar"
             else {**slice_, "tension_range_bins": [load_case]})
    result = _HANDLERS["synthetic_rope_mooring_fatigue"](rope_atlas, point)
    assert result["in_range"] is False
    assert result["value"] is None
    assert "screening_status" not in result
    assert "screening_scope" not in result


# -- review round 4, item 2: DFF and design life must be positive finite numbers --


# Chain at 216 kN: 216 x 1,000 / 8,000 = 27 MPa; D = 1e6 x 27^3 / 6e10 = 0.32805;
# life 25 / D = 76.2079 yr; margin 76.2079 / (25 x 5) = 0.609663, a fail. Read as 1.0,
# YAML ``dff: true`` gave 3.048316, a pass.
_CHAIN_27 = {**_CHAIN, "tension_range_kN": 216.0, "n_cycles": 1.0e6}
# Rope: R = 3,000 / 10,000 = 0.3; D = 1e6 x 0.3^13.46 / 0.259 = 0.353795516;
# margin 25 / D / (25 x 60) = 0.0471082, a fail; ``true`` gave 2.82649, a pass.
_ROPE_30 = {**_ROPE, "MBL_kN": 10000.0, "tension_range_kN": 3000.0, "n_cycles": 1.0e6}


def test_safety_input_cases_fail_on_valid_inputs(rope_atlas, chain_atlas):
    from digitalmodel.parametric.query import _HANDLERS

    chain = _HANDLERS["mooring_fatigue"](chain_atlas, dict(_CHAIN_27))
    assert chain["total_damage"] == pytest.approx(0.32805, rel=1e-9, abs=0.0)
    assert chain["dff_margin"] == pytest.approx(0.609663, rel=1e-6)
    assert chain["screening_status"] == "fail"
    rope = _HANDLERS["synthetic_rope_mooring_fatigue"](rope_atlas, dict(_ROPE_30))
    assert rope["total_damage"] == pytest.approx(0.353795516, rel=1e-7)
    assert rope["dff_margin"] == pytest.approx(0.0471082, rel=1e-5)
    assert rope["screening_status"] == "fail"


_BAD_SAFETY = {"true": True, "false": False, "zero": 0.0, "negative": -5.0, "nan": math.nan,
               "inf": math.inf, "text": "x", "null": None, "missing": "missing"}


@pytest.mark.parametrize("key", ["dff", "design_life_years"])
@pytest.mark.parametrize("bad", list(_BAD_SAFETY.values()), ids=list(_BAD_SAFETY))
@pytest.mark.parametrize("basename", ["synthetic_rope_mooring_fatigue", "mooring_fatigue"])
def test_invalid_dff_or_design_life_escalates(rope_atlas, chain_atlas, basename, key, bad):
    from digitalmodel.parametric.query import _HANDLERS

    atlas, point = ((rope_atlas, dict(_ROPE_30)) if basename == "synthetic_rope_mooring_fatigue"
                    else (chain_atlas, dict(_CHAIN_27)))
    if bad == "missing":
        del point[key]
    else:
        point[key] = bad
    result = _HANDLERS[basename](atlas, point)
    assert result["in_range"] is False
    assert result["action"] == "escalate"
    assert result["value"] is None
    assert key in result["reason"]
    assert "screening_status" not in result


@pytest.mark.parametrize("bad", [True, math.inf, 0.0, None], ids=["true", "inf", "zero", "null"])
def test_annual_damage_rejects_invalid_dff_before_lookup(bad):
    """Same guard on the spectral-fatigue handler; it runs before any atlas lookup."""
    from digitalmodel.parametric.query import _handle_annual_damage

    result = _handle_annual_damage(SimpleNamespace(atlas_id="stub"),
                                   {"design_life_years": 20.0, "dff": bad})
    assert result["in_range"] is False
    assert result["value"] is None
    assert "screening_status" not in result


# -- review round 5, item 1: a verdict must not rest on rounded lifetimes --


# Same 27 MPa chain point, D = 0.32805. At DFF 3.45 the margin is
# 1 / (3.45 x 0.32805) = 0.883570, a fail at any design life; 5e-324 yr made the
# life (1.5e-323) and the required life (1.5e-323) round to the same subnormal and
# read as a pass. At DFF 2 the margin is 1 / (2 x 0.32805) = 1.524158, a pass at any
# design life; 1e308 yr overflowed both lives to inf and read as a fail. The life and
# required life cannot be stated there, so the query escalates without a status.
@pytest.mark.parametrize("life, dff", [(5e-324, 3.45), (1e308, 2.0), (1e-310, 2.0)],
                         ids=["subnormal", "overflow", "subnormal-pass"])
def test_unrepresentable_life_escalates(chain_atlas, life, dff):
    from digitalmodel.parametric.query import _HANDLERS

    result = _HANDLERS["mooring_fatigue"](
        chain_atlas, dict(_CHAIN_27, design_life_years=life, dff=dff))
    assert result["in_range"] is False
    assert result["action"] == "escalate"
    assert result["value"] is None
    assert "screening_status" not in result


@pytest.mark.parametrize("life, dff, margin, status",
                         [(25.0, 3.45, 0.883570, "fail"), (1.0e-6, 3.45, 0.883570, "fail"),
                          (25.0, 2.0, 1.524158, "pass"), (1.0e300, 2.0, 1.524158, "pass")])
def test_margin_does_not_depend_on_design_life(chain_atlas, life, dff, margin, status):
    """1 / (DFF x D): the design life cancels from the margin for a fixed cycle history."""
    from digitalmodel.parametric.query import _HANDLERS

    result = _HANDLERS["mooring_fatigue"](
        chain_atlas, dict(_CHAIN_27, design_life_years=life, dff=dff))
    assert result["dff_margin"] == pytest.approx(margin, rel=1e-6, abs=0.0)
    assert result["screening_status"] == status


def test_annual_damage_margin_overflow_escalates(monkeypatch):
    """Spectral handler: 1e308 yr x DFF 2 overflows the required life; escalate, no status."""
    from digitalmodel.parametric import query

    atlas = SimpleNamespace(atlas_id="stub", provenance={}, validation={"threshold": 0.1},
                            predict=lambda p: SimpleNamespace(in_range=True, value=1.0e-3),
                            local_error=lambda p: 0.01)
    result = query._handle_annual_damage(atlas, {"design_life_years": 1e308, "dff": 2.0})
    assert result["in_range"] is False
    assert "screening_status" not in result


def _annual_stub(annual=1.0e-3, error=0.01):
    return SimpleNamespace(atlas_id="stub", provenance={}, validation={"threshold": 0.1},
                           predict=lambda p: SimpleNamespace(in_range=True, value=annual),
                           local_error=lambda p: error)


@pytest.mark.parametrize("life, hand", [(25.0, 4.0e-23), (3e-321, 3.334468753e299),
                                        (5e-324, 2.024022533e302)],
                         ids=["normal", "tiny", "smallest"])
def test_annual_life_is_one_over_annual_damage(life, hand):
    """Review round 5, item 2: life = 1 / 0.001 = 1,000 yr, band 900-1,100 yr, at any
    design life. Margin = 1,000 / (L x 1e24) with the represented L: 3e-321 is
    607 x 2^-1074 = 2.99897847026e-321, margin 3.334468753e299; 5e-324 is 2^-1074,
    margin 2.024022533e302. Annual x L rounded first gave 607 yr, then infinity."""
    from fractions import Fraction

    from digitalmodel.parametric import query

    result = query._handle_annual_damage(_annual_stub(), {"design_life_years": life, "dff": 1e24})
    margin = float(Fraction(1000) / (Fraction(life) * Fraction(1e24)))
    assert result["value"] == pytest.approx(1000.0, rel=1e-12, abs=0.0)
    assert result["confidence"]["band"] == pytest.approx([900.0, 1100.0], rel=1e-12, abs=0.0)
    assert result["dff_margin"] == pytest.approx(margin, rel=1e-12, abs=0.0)
    assert result["dff_margin"] == pytest.approx(hand, rel=1e-9, abs=0.0)
    assert result["screening_status"] == ("fail" if life == 25.0 else "pass")


def test_bin_dff_that_zeroes_the_denominator_escalates(chain_atlas):
    """DFF 5e-324 x D 0.32805 rounds to 0; it raised ZeroDivisionError. Escalate, no status."""
    from digitalmodel.parametric.query import _HANDLERS

    result = _HANDLERS["mooring_fatigue"](
        chain_atlas, dict(_CHAIN_27, design_life_years=25.0, dff=5e-324))
    assert result["in_range"] is False
    assert "screening_status" not in result


# -- review round 7, item 1: no overflow may stand in for a stated result --


# 216 kN, L 5.5e307 yr, DFF 2: D = 27^3 / 60,000 = 0.32805, life 5.5e307 / D =
# 1.676573693e308 yr, required life 1.1e308 yr, margin 1.524158. The upper life band end
# 1.1 x life = 1.844e308 yr exceeds the largest float 1.797693135e308 and overflowed to
# inf, read as zero damage: pass, band [1.509e308, inf].
# 320 kN, L 1e308 yr, DFF 2: D = 40^3 / 60,000 = 1.066666667, life 9.375e307 yr,
# margin 0.46875; the required life 2e308 yr overflowed and the query issued a fail.
@pytest.mark.parametrize("load, life", [(216.0, 5.5e307), (320.0, 1.0e308)],
                         ids=["band-end-overflow", "required-life-overflow"])
def test_overflowed_life_band_or_required_life_escalates(chain_atlas, load, life):
    from digitalmodel.parametric.query import _HANDLERS

    result = _HANDLERS["mooring_fatigue"](
        chain_atlas, dict(_CHAIN_27, tension_range_kN=load, design_life_years=life, dff=2.0))
    assert result["in_range"] is False
    assert result["action"] == "escalate"
    assert result["value"] is None
    assert "screening_status" not in result


@pytest.mark.parametrize("annual", [-1.0e-3, math.nan], ids=["negative", "nan"])
def test_annual_damage_negative_or_nan_escalates(annual):
    """Only damage exactly 0 is an infinite life; a negative or NaN rate escalates."""
    from digitalmodel.parametric import query

    result = query._handle_annual_damage(_annual_stub(annual), {"design_life_years": 25.0,
                                                                "dff": 2.0})
    assert result["in_range"] is False
    assert "screening_status" not in result


def test_zero_damage_is_an_infinite_life_pass():
    from digitalmodel.parametric import query

    result = query._handle_annual_damage(_annual_stub(0.0), {"design_life_years": 25.0,
                                                             "dff": 2.0})
    assert result["value"] == math.inf and result["dff_margin"] == math.inf
    assert result["confidence"]["band"] == [math.inf, math.inf]
    assert result["screening_status"] == "pass"


@pytest.mark.parametrize("basename", ["pile_capacity", "anchor_capacity"])
@pytest.mark.parametrize("demand", [-3000.0, True, False, math.nan, math.inf, "bad", 10**400,
                                    None, "missing"],
                         ids=["negative", "true", "false", "nan", "inf", "text", "overflow",
                              "null", "missing"])
def test_invalid_demand_raises(request, basename, demand):
    """Pile at factor 2: 3,000 kN fails at 1.225821; -3,000 passed at -1.225821 and
    ``true`` at 1 x 2 / 4,894.6797 = 0.000408607 (anchor 2 / 11,427.5433 = 0.000175016)."""
    from digitalmodel.parametric.query import _HANDLERS

    atlas, point = _capacity_case(request, basename)
    point = {**point, "factor_of_safety": 2.0}
    if demand == "missing":
        del point["demand_kN"]
    else:
        point["demand_kN"] = demand
    with pytest.raises(ValueError, match="demand_kN"):
        _HANDLERS[basename](atlas, point)


def test_zero_demand_is_a_valid_magnitude(pile_atlas):
    from digitalmodel.parametric.query import _HANDLERS

    result = _HANDLERS["pile_capacity"](pile_atlas, {**_PILE, "demand_kN": 0.0,
                                                     "factor_of_safety": 2.0})
    assert result["value"] == 0.0 and result["screening_status"] == "pass"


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
    assert result["value"] == pytest.approx(1.225821, abs=1e-6)
    assert result["screening_status"] == "fail"


@pytest.mark.parametrize("basename, fos, expected, capacity", [
    ("pile_capacity", 2.0, 2000.0 * 2.0 / PILE_CAPACITY_KN, PILE_CAPACITY_KN),
    ("pile_capacity", "2.0", 2000.0 * 2.0 / PILE_CAPACITY_KN, PILE_CAPACITY_KN),
    ("anchor_capacity", 1.5, 5000.0 * 1.5 / ANCHOR_CAPACITY_KN, ANCHOR_CAPACITY_KN),
], ids=["pile-2.0", "pile-text-2.0", "anchor-1.5"])
def test_capacity_demand_valid_factor_hand_values(request, basename, fos, expected, capacity):
    """Pile 2,000 x 2 / 4,894.6797 = 0.817214; anchor 5,000 x 1.5 / 11,427.5433 = 0.656309."""
    from digitalmodel.parametric.query import _HANDLERS

    atlas, point = _capacity_case(request, basename)
    result = _HANDLERS[basename](atlas, {**point, "factor_of_safety": fos})
    assert result["in_range"] is True
    assert result["factor_of_safety"] == float(fos)
    assert result["capacity_kN"] == pytest.approx(capacity, rel=1e-6)
    assert result["value"] == pytest.approx(expected, rel=1e-6)
    assert result["screening_status"] == "pass"


# Review R5.2: 1e308 kN x 2 overflowed before dividing by the capacity and gave
# inf, band [inf, inf]. Divided first: pile 1e308 / 4,894.679728 x 2 = 4.086069184e304,
# anchor 1e308 / 11,427.543277 x 2 = 1.750157450e304, both fail.
@pytest.mark.parametrize("basename, hand", [("pile_capacity", 4.086069184e304),
                                            ("anchor_capacity", 1.750157450e304)])
def test_huge_demand_gives_the_finite_utilisation(request, basename, hand):
    from digitalmodel.parametric.query import _HANDLERS

    atlas, point = _capacity_case(request, basename)
    result = _HANDLERS[basename](atlas, {**point, "demand_kN": 1e308, "factor_of_safety": 2.0})
    assert result["value"] == pytest.approx(hand, rel=1e-6, abs=0.0)
    assert all(math.isfinite(x) for x in result["confidence"]["band"])
    assert result["screening_status"] == "fail"


def test_unreportable_utilisation_escalates(pile_atlas):
    """1e308 / 4,894.68 x 1e10 = 2.04e314 overflows: escalate, no status."""
    from digitalmodel.parametric.query import _HANDLERS

    result = _HANDLERS["pile_capacity"](pile_atlas, {**_PILE, "demand_kN": 1e308,
                                                     "factor_of_safety": 1e10})
    assert result["in_range"] is False
    assert result["value"] is None
    assert "screening_status" not in result


# Review R6.2: dividing first underflowed. 1e-320 kN is 2,024 x 2^-1074 kN;
# / capacity gave 0, band [0, 0], pass. Multiplying first: 2,024 x 2^-1074 x 1e308 =
# 9.99988867e-13 kN, / 4,894.679728 = 2.043011847e-16 (band at e = 0.10
# [1.838710662e-16, 2.247313032e-16]) and / 11,427.543277 = 8.750689828e-17. At 2e-320 kN
# (4,048 x 2^-1074) the pile gave 4.940656458e-16 instead of 4.086023694e-16.
@pytest.mark.parametrize("basename, demand, hand", [
    ("pile_capacity", 1e-320, 2.043011847e-16),
    ("anchor_capacity", 1e-320, 8.750689828e-17),
    ("pile_capacity", 2e-320, 4.086023694e-16),
    ("anchor_capacity", 2e-320, 1.750137966e-16),
])
def test_tiny_demand_huge_factor_keeps_the_utilisation(request, basename, demand, hand):
    from digitalmodel.parametric.query import _HANDLERS

    atlas, point = _capacity_case(request, basename)
    result = _HANDLERS[basename](atlas, {**point, "demand_kN": demand,
                                         "factor_of_safety": 1e308})
    assert result["value"] == pytest.approx(hand, rel=1e-6, abs=0.0)
    lo, hi = result["confidence"]["band"]
    assert 0.0 < lo <= hand <= hi


def test_positive_demand_underflowing_utilisation_escalates(pile_atlas):
    """1e-320 kN x 2 = 4,048 x 2^-1074 kN; / 4,894.68 = 0.827 x 2^-1074 rounds to the
    subnormal 2^-1074 (the anchor's 0.354 x 2^-1074 rounds to zero): escalate, no status."""
    from digitalmodel.parametric.query import _HANDLERS

    result = _HANDLERS["pile_capacity"](pile_atlas, {**_PILE, "demand_kN": 1e-320,
                                                     "factor_of_safety": 2.0})
    assert result["in_range"] is False
    assert result["value"] is None
    assert "screening_status" not in result


# Review R7.4: numeric text "1e-325" converts to 0.0 (and "-1e-325" to -0.0), so a
# positive load read as a genuine zero and passed at utilisation 0. Exact: 1e-325 x 1e308
# = 1e-17 kN gives pile 1e-17 / 4,894.679728 = 2.043034592e-21 and anchor
# 1e-17 / 11,427.543277 = 8.750787249e-22. Nonzero text that converts to zero raises;
# negative text raises; "0" stays a valid zero demand.
@pytest.mark.parametrize("basename", ["pile_capacity", "anchor_capacity"])
@pytest.mark.parametrize("demand", ["1e-325", "-1e-325", "1e-400"])
def test_nonzero_demand_text_that_converts_to_zero_raises(request, basename, demand):
    from digitalmodel.parametric.query import _handle_capacity_demand

    atlas, point = _capacity_case(request, basename)
    with pytest.raises(ValueError, match="demand_kN"):
        _handle_capacity_demand(atlas, {**point, "demand_kN": demand,
                                        "factor_of_safety": 1e308})


@pytest.mark.parametrize("basename", ["pile_capacity", "anchor_capacity"])
@pytest.mark.parametrize("demand", ["0", "-0", "0.0e5", 0, -0.0])
def test_zero_demand_text_is_still_a_genuine_zero(request, basename, demand):
    from digitalmodel.parametric.query import _handle_capacity_demand

    atlas, point = _capacity_case(request, basename)
    result = _handle_capacity_demand(atlas, {**point, "demand_kN": demand,
                                             "factor_of_safety": 1e308})
    assert result["value"] == 0.0
    assert math.copysign(1.0, result["value"]) == 1.0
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
    assert u == math.inf


def test_mudmat_positive_capacity_unchanged(monkeypatch):
    """Applied H is the fixed 200 kN and FoS 2.0: sliding 800 kN -> 200 / 400 = 0.5,
    bearing 10000 kN -> 1000 / 5000 = 0.2; the governing utilisation is 0.5."""
    import digitalmodel.geotechnical.mudmat as mudmat
    from digitalmodel.parametric.generate import RESPONSE_FUNCS

    monkeypatch.setattr(mudmat, "mudmat_bearing_capacity", _stub_capacity(10000.0, 800.0))
    u = RESPONSE_FUNCS["mudmat_bearing_capacity"](
        {"vertical_load_kN": 1000.0, "undrained_shear_strength_kpa": 20.0})
    assert u == pytest.approx(0.5, rel=1e-12)
