# ABOUTME: Tests for the stiffened-panel design-window grid builder
# ABOUTME: (panel_design_explorer.py): shape, monotonicity, allowable boundary.
"""Tests for digitalmodel.structural.panel_design_explorer."""

import pytest

from digitalmodel.structural.panel_design_explorer import (
    ExplorerConfig,
    build_design_grids,
    combo_key,
    MODE_CODE,
)


@pytest.fixture(scope="module")
def small_grids():
    # Small config -> fast, deterministic.
    cfg = ExplorerConfig(
        grades=["Grade A", "AH36"],
        spacings=[700.0],
        spans=[2400.0, 3600.0],
        tau_levels=[0.0, 60.0],
        thickness_min=8.0, thickness_max=16.0, thickness_step=2.0,
        load_min=0.0, load_max=200.0, load_step=50.0,
    )
    return cfg, build_design_grids(cfg)


def test_structure_and_keys(small_grids):
    cfg, d = small_grids
    assert set(d.keys()) >= {"meta", "thickness", "load", "grades", "spans",
                             "taus", "grids"}
    # combo count = grades x profiles x spacings x spans x shear levels
    expected = (len(cfg.grades) * len(cfg.profiles) * len(cfg.spacings)
                * len(cfg.spans) * len(cfg.tau_levels))
    assert len(d["grids"]) == expected
    assert combo_key("AH36", "T400x120", 700.0, 2400.0, 0.0) in d["grids"]


def test_grid_dimensions(small_grids):
    cfg, d = small_grids
    nt, nl = len(d["thickness"]), len(d["load"])
    for g in d["grids"].values():
        assert len(g["util"]) == nl          # rows = loads
        assert all(len(row) == nt for row in g["util"])
        assert len(g["mode"]) == nl
        assert len(g["allow"]) == nt          # one allowable per thickness


def test_utilisation_increases_with_load(small_grids):
    cfg, d = small_grids
    g = d["grids"][combo_key("AH36", "T400x120", 700.0, 2400.0, 0.0)]
    col = 2  # a fixed thickness column
    util_by_load = [g["util"][j][col] for j in range(len(d["load"]))]
    assert util_by_load == sorted(util_by_load)   # non-decreasing in load


def test_zero_load_and_shear_zero_utilisation(small_grids):
    cfg, d = small_grids
    j0 = d["load"].index(0.0)
    # Only the zero-shear grids (key ends "|0") are unloaded at axial load 0;
    # with shear present, util > 0 even at zero axial load.
    for k, g in d["grids"].items():
        if k.endswith("|0"):
            assert all(u == pytest.approx(0.0) for u in g["util"][j0])


def test_shear_raises_zero_axial_utilisation(small_grids):
    cfg, d = small_grids
    j0 = d["load"].index(0.0)
    sheared = d["grids"][combo_key("AH36", "T400x120", 700.0, 2400.0, 60.0)]
    # Pure shear (zero axial) must produce a positive utilisation.
    assert any(u > 0 for u in sheared["util"][j0])


def test_allowable_boundary_consistent(small_grids):
    cfg, d = small_grids
    g = d["grids"][combo_key("AH36", "T400x120", 700.0, 2400.0, 0.0)]
    for i, t in enumerate(d["thickness"]):
        allow = g["allow"][i]
        if allow is None:
            continue
        j = d["load"].index(allow)
        assert g["util"][j][i] <= 1.0 + 1e-9     # allowable load passes
        if j + 1 < len(d["load"]):
            assert g["util"][j + 1][i] > 1.0     # next load step fails


def test_modes_are_valid_codes(small_grids):
    cfg, d = small_grids
    valid = set(MODE_CODE.values())
    for g in d["grids"].values():
        for row in g["mode"]:
            assert all(m in valid for m in row)


def test_higher_grade_allows_more_load(small_grids):
    cfg, d = small_grids
    a = d["grids"][combo_key("Grade A", "T400x120", 700.0, 2400.0, 0.0)]
    b = d["grids"][combo_key("AH36", "T400x120", 700.0, 2400.0, 0.0)]
    # At each thickness, the higher-yield grade's allowable load is >= Grade A.
    for i in range(len(d["thickness"])):
        if a["allow"][i] is not None and b["allow"][i] is not None:
            assert b["allow"][i] >= a["allow"][i]


def test_longer_span_never_allows_more_load(small_grids):
    cfg, d = small_grids
    short = d["grids"][combo_key("AH36", "T400x120", 700.0, 2400.0, 0.0)]
    longp = d["grids"][combo_key("AH36", "T400x120", 700.0, 3600.0, 0.0)]
    # A longer frame span worsens column/tripping -> allowable load cannot rise.
    for i in range(len(d["thickness"])):
        if short["allow"][i] is not None and longp["allow"][i] is not None:
            assert longp["allow"][i] <= short["allow"][i]


def test_more_shear_never_allows_more_axial_load(small_grids):
    cfg, d = small_grids
    no_shear = d["grids"][combo_key("AH36", "T400x120", 700.0, 2400.0, 0.0)]
    sheared = d["grids"][combo_key("AH36", "T400x120", 700.0, 2400.0, 60.0)]
    # Added shear consumes capacity -> allowable axial load cannot rise.
    for i in range(len(d["thickness"])):
        if no_shear["allow"][i] is not None and sheared["allow"][i] is not None:
            assert sheared["allow"][i] <= no_shear["allow"][i]


def _one_panel(**changes):
    from dataclasses import replace

    cfg = ExplorerConfig(grades=["Grade A"], spacings=[600], spans=[2400], tau_levels=[0],
                         thickness_min=8, thickness_max=8, load_max=96, load_step=20)
    return replace(cfg, **changes)


def test_last_step_stays_inside_requested_window():
    grid = build_design_grids(_one_panel(thickness_max=8.9))
    assert grid["load"] == [0, 20, 40, 60, 80]
    assert grid["thickness"] == [8, 8.5]
    assert grid["grids"]["Grade A|T250x90|600|2400|0"]["allow"] == [80, 80]


@pytest.mark.parametrize("change", [
    {"load_step": 0}, {"thickness_step": -1}, {"load_min": True}, {"load_max": float("inf")},
    {"load_step": float("nan")}, {"load_max": -1}, {"spans": []}, {"profiles": []},
    {"tau_levels": []}, {"grades": ["unknown"]},
])
def test_invalid_axes_do_not_return_validated_grids(change):
    with pytest.raises((ValueError, TypeError), match="load|thickness|spans|profiles|tau|grade"):
        build_design_grids(_one_panel(**change))


def test_grid_probe_shows_failure_above_column_limit():
    grid = build_design_grids(_one_panel(load_min=107.364, load_max=107.364))
    panel = grid["grids"]["Grade A|T250x90|600|2400|0"]
    assert panel["allow"] == [None]
    assert panel["util"][0][0] == pytest.approx(107.364 / 107.36232052, abs=5e-6)


def test_new_explorer_has_independent_default_dimensions(monkeypatch):
    cfg = _one_panel()
    for key, value in cfg.profiles[1].items():
        if key != "name":
            monkeypatch.setitem(cfg.profiles[0], key, value)
    grid = build_design_grids(_one_panel(load_min=110, load_max=110))
    assert grid["grids"]["Grade A|T250x90|600|2400|0"]["allow"] == [None]


@pytest.mark.parametrize("change", [{"flange_width": 0}, {"flange_thickness": 0},
                                    {"web_thickness": True}, {"name": ""}, {"name": None},
                                    {"web_height": None}, {"web_height": "250"}])
def test_bad_tee_cannot_receive_passing_loads(change):
    from digitalmodel.structural.panel_buckling_parametric import PanelSweepConfig, run_sweep

    cfg = _one_panel()
    profiles = [dict(cfg.profiles[0], **change)]
    for call in (lambda: build_design_grids(_one_panel(profiles=profiles)),
                 lambda: run_sweep(PanelSweepConfig([8], [600], profiles, [(40, 0)], ["Grade A"]))):
        with pytest.raises((ValueError, TypeError), match=next(iter(change))):
            call()


def test_duplicate_profile_names_cannot_replace_a_failed_panel():
    from digitalmodel.structural.panel_buckling_parametric import PanelSweepConfig, run_sweep

    first, second = _one_panel().profiles[:2]
    profiles = [first, dict(second, name=first["name"])]
    with pytest.raises(ValueError, match="profile"):
        build_design_grids(_one_panel(profiles=profiles, load_min=110, load_max=110))
    with pytest.raises(ValueError, match="profile"):
        run_sweep(PanelSweepConfig([8], [600], profiles, [(110, 0)], ["Grade A"]))


def test_distinct_spans_keep_opposite_decisions_near_limit():
    spans = [2400.004, 2399.996]
    cfg = _one_panel(spans=spans, load_min=107.36235, load_max=107.36235)
    result = build_design_grids(cfg)
    assert result["spans"] == ["2400.004", "2399.996"]
    for span, capacity in zip(spans, (107.36216747, 107.36247358)):
        grid = result["grids"][combo_key("Grade A", "T250x90", 600, span, 0)]
        assert grid["allow"] == [107.36235 if 107.36235 <= capacity else None]


def test_grid_preserves_narrow_integer_tee_dimensions():
    import numpy as np

    cfg = _one_panel(load_min=110, load_max=110)
    cfg.profiles = [dict(cfg.profiles[0], flange_width=np.int8(90),
                         flange_thickness=np.int8(12))]
    grid = build_design_grids(cfg)["grids"]["Grade A|T250x90|600|2400|0"]
    # 90 * 12 = 1080 mm². Pure compression, 110 * 8380 N / 899696.246 N.
    assert grid["util"] == [[1.0246]]
    assert grid["allow"] == [None]
