"""Catenary lookup table (#6135): invariants, hand-checked cells and the website tool.

The hand values use the grounded-catenary closed form written out here, not the
module: w = m g / 1000, a = H / w, s = sqrt(z^2 + 2 a z),
x = a ln(1 + r + sqrt(r^2 + 2 r)) with r = z / a, T = sqrt(H^2 + (w s)^2) (which
equals H + w z), k_geom = w / (acosh(1 + r) - 2 z / s), k_el = EA / L.
"""

from __future__ import annotations

import json
import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.lookup import check, lookup
from digitalmodel.lookup import catenary

DATA = Path(__file__).parent / "data" / "catenary_deckhand_cells.json"
H = catenary.tension_axis()


def _hand(wkg, ea, z, h, length):
    w = wkg * 9.81 / 1000
    a = h / w
    r = z / a
    s = math.sqrt(z * z + 2 * a * z)
    ac = math.log(1 + r + math.sqrt(r * r + 2 * r))
    # MoorPy 1.3.0, Catenary.py eval_func_cat, grounded, infinite EA.
    # Invert d(X,z)/d(H,V) for the geometric and vertical stiffnesses.
    v, t = w * s, h + w * z
    xx, xz, zz = (math.asinh(v / h) - v / t) / w, (h / t - 1) / w, v / (t * w)
    det = xx * zz - xz**2
    kg, ke = zz / det, ea / length
    return {"arc_length_m": s, "span_m": a * ac, "fairlead_tension_kn": math.hypot(h, v),
            "vertical_tension_kn": v, "fairlead_angle_deg": math.degrees(math.atan(v / h)),
            "grounded_fraction": 1 - s / length, "k_vertical_kn_m": xx / det,
            "grounded_length_m": length - s, "anchor_offset_m": length - s + a * ac,
            "k_geometric_kn_m": kg, "k_elastic_kn_m": ke, "k_horizontal_kn_m": 1 / (1 / kg + 1 / ke)}


# (weight kg/m, EA kN, depth m, H kN, length m) -> values shown in docs/lookup/catenary/README.md
SPOT = [
    ((100.0, 5.0e5, 100.0, H[4], 1000.0), {"arc_length_m": 462.4647, "fairlead_tension_kn": 1098.1,
                                           "anchor_offset_m": 985.446908, "k_horizontal_kn_m": 110.251399}),
    ((300.0, 5.0e5, 300.0, H[3], 2000.0), {"arc_length_m": 393.027343, "fairlead_tension_kn": 1199.127766,
                                           "anchor_offset_m": 1822.752816, "k_horizontal_kn_m": 5.965500}),
    ((10.0, 5.0e5, 2000.0, H[2], 4000.0), {"arc_length_m": 2842.089367, "fairlead_tension_kn": 296.2,
                                           "anchor_offset_m": 2941.004873, "k_horizontal_kn_m": 0.2863523}),
    ((700.0, 5.0e5, 50.0, H[6], 500.0), {"arc_length_m": 384.868807, "fairlead_tension_kn": 10343.35,
                                         "anchor_offset_m": 495.654796, "k_horizontal_kn_m": 823.010349}),
    ((30.0, 5.0e5, 1000.0, H[5], 6000.0), {"arc_length_m": 4742.379591, "fairlead_tension_kn": 3456.57766,
                                           "anchor_offset_m": 5858.149054, "k_horizontal_kn_m": 29.564775}),
]


@pytest.fixture(scope="module")
def small():
    return catenary.build_table(weight_kg_m=[10.0, 100.0, 700.0], ea_kn=[1.0e5, 2.0e6],
                                depth_m=[50.0, 1000.0], h_kn=[10.0, 100.0, 1000.0, 10000.0],
                                length_m=[200.0, 2000.0], max_cells=2000)


@pytest.mark.parametrize("inputs,shown", SPOT, ids=[f"spot{i + 1}" for i in range(len(SPOT))])
def test_spot_cells_match_hand_calculation(inputs, shown):
    cell = catenary.catenary_cell(*inputs)
    hand = _hand(*inputs)
    assert cell["status"] == "ok" and not cell["lifted_off"]
    for key, value in hand.items():
        assert cell[key] == pytest.approx(value, rel=1e-12), key
    for key, value in shown.items():
        assert cell[key] == pytest.approx(value, rel=1e-6), key
    # second check of the tension: T = H + w z on a grounded catenary
    w = inputs[0] * 9.81 / 1000
    assert cell["fairlead_tension_kn"] == pytest.approx(inputs[3] + w * inputs[2], rel=1e-12)


def test_lift_off_cell_is_flagged_not_dropped():
    cell = catenary.catenary_cell(100.0, 5.0e5, 100.0, 1000.0, 200.0)
    assert cell["status"] == "lift-off" and cell["lifted_off"] and cell["near_liftoff"]
    assert math.isnan(cell["fairlead_tension_kn"])


def test_near_liftoff_flag_at_five_percent():
    # Lift-off at H = w (L^2 - z^2) / (2 z): just below it nearly all the line hangs.
    w = 100.0 * 9.81 / 1000
    h_lift = w * (500.0**2 - 100.0**2) / (2 * 100.0)
    near = catenary.catenary_cell(100.0, 5.0e5, 100.0, 0.99 * h_lift, 500.0)
    far = catenary.catenary_cell(100.0, 5.0e5, 100.0, 0.2 * h_lift, 500.0)
    assert near["near_liftoff"] and not near["lifted_off"]
    assert not far["near_liftoff"]


def test_small_table_keeps_every_invariant(small):
    report = check(small, catenary.catenary_invariants())
    assert report.ok, [v.detail for v in report.violations[:5]]
    assert any(r["lifted_off"] for r in small) and any(r["status"] == "ok" for r in small)
    assert report.checked["offset non-decreasing in H"] > 0


def test_issue_wording_of_invariant_3_is_contradicted(small):
    counts = catenary.issue_wording_counts(small)
    assert counts["pairs_longer"] == 0 and counts["pairs_shorter"] > 0


def test_invariants_catch_a_planted_break(small):
    import copy

    broken = copy.deepcopy(small)
    row = next(r for r in broken if r["status"] == "ok")
    row["k_horizontal_kn_m"] = 2 * row["k_geometric_kn_m"]
    row["fairlead_tension_kn"] = 0.5 * row["h_kn"]
    report = check(broken, catenary.catenary_invariants())
    names = {v.invariant for v in report.violations}
    assert {"elastic not stiffer than inextensible", "fairlead tension at least H"} <= names


def test_lookup_interpolates_inside_a_valid_region(small):
    point = {"weight_kg_m": 100.0, "ea_kn": 1.0e5, "depth_m": 50.0, "h_kn": 1000.0,
             "length_m": 2000.0}
    res = lookup(small, point, ["fairlead_tension_kn"])
    assert res.values["fairlead_tension_kn"] == pytest.approx(1000.0 + 0.981 * 50.0, rel=1e-12)


def test_website_tool_cells_match_the_table():
    data = json.loads(DATA.read_text(encoding="utf-8"))
    assert len(data["cells"]) >= 10
    pairs = {"fairlead_tension_kn": "fairlead_tension_kn", "arc_length_m": "arc_length_m",
             "span_m": "horizontal_distance_m", "grounded_length_m": "grounded_length_m",
             "fairlead_angle_deg": "fairlead_angle_deg"}
    for rec in data["cells"]:
        cell = catenary.catenary_cell(rec["weight_kg_m"], 1.0e5, rec["depth_m"], rec["h_kn"],
                                      rec["length_m"])
        assert rec["refused"] == cell["lifted_off"], rec
        if rec["refused"]:
            assert "suspended arc length" in rec["message"]
            continue
        for ours, theirs in pairs.items():
            assert cell[ours] == pytest.approx(rec[theirs], rel=1e-12), (ours, rec)


def test_summary_records_the_full_build():
    summary = json.loads((Path(__file__).parents[2] / "docs" / "lookup" / "catenary"
                          / "summary.json").read_text(encoding="utf-8"))
    refined = summary["refined_table"]
    assert all(n == 0 for n in refined["violations"].values())
    assert refined["cells"] == math.prod(refined["axes"].values()) == 57_915
    assert refined["status"]["ok"] == refined["checked"]["fairlead tension at least H"] == 35_208
    assert summary["timing"]["trusted_points_away_from_flags"] == 1075
    assert refined["cells"] == refined["status"]["ok"] + refined["status"]["lift-off"]
    assert summary["issue_wording_invariant_3"]["pairs_longer"] == 0
    tool = summary["website_tool"]
    assert tool["lift_off_accepted"] == 0 and tool["valid_refused"] == 0
    assert max(tool["worst_rel"].values()) < 1e-12


@pytest.mark.parametrize("bad", [None, True, False, "10", "", [], 0, -1, math.nan, math.inf, 10**400,
                                 np.timedelta64(100, "ns")])
def test_reject_invalid_cell_and_axis_before_coercion(bad):
    point = dict(weight_kg_m=100, ea_kn=1e5, depth_m=100, h_kn=1000, length_m=1000)
    for key in point:
        args = {**point, key: bad}
        with pytest.raises(ValueError, match=key):
            catenary.catenary_cell(**args)
        with pytest.raises(ValueError, match=key):
            catenary.build_table(**{k: [v] for k, v in args.items()})


@pytest.mark.parametrize("axis", [bytearray(b"100"), memoryview(b"100")])
def test_encoded_weight_is_not_a_grid(axis):
    with pytest.raises(ValueError, match="weight_kg_m"):
        catenary.build_table(axis, [5e5], [100], [1000], [1000], refine=False)
    # T = H + w z = 1000 + (100 * 9.81 / 1000) * 100 kN.
    row = catenary.build_table([np.int64(100)], [5e5], [100], [1000], [1000])[0]
    assert row["fairlead_tension_kn"] == pytest.approx(1098.1)


def test_lift_off_does_not_hide_invalid_ea():
    with pytest.raises(ValueError, match="ea_kn"):
        catenary.catenary_cell(100, math.nan, 100, 1000, 200)


@pytest.mark.parametrize("h,length", [(1e18, 1e12), (1e17, 1e12), (1e308, 1e308)])
def test_unresolved_reach_cannot_pass_as_a_cell(h, length):
    # At 1e18 kN, 1 + z/a rounds to 1 although the span is about 1.43e10 m.
    with pytest.raises(ValueError):
        catenary.catenary_cell(100, 1e5, 100, h, length)


def test_exact_grounded_fraction_and_lift_off():
    # s=0.95 L and s=L, from H=w(s²-z²)/(2z), w=0.0981 kN/m.
    def cell(h):
        return catenary.catenary_cell(10, 1e5, 1000, h, 2000)

    edge = cell(128.02050000000003)
    assert edge["grounded_fraction"] == pytest.approx(0.05)
    assert not edge["near_liftoff"]
    assert cell(128.020501)["near_liftoff"]
    assert not cell(147.15)["lifted_off"]
    assert cell(147.15 * (1 + 1e-9))["lifted_off"]


@pytest.mark.parametrize("n", [math.nan, None, True, "7", [], 0, 1, -1, 1e100, 10**100,
                               np.timedelta64(5, "ns")])
def test_tension_axis_needs_two_endpoints(n):
    with pytest.raises(ValueError, match="n"):
        catenary.tension_axis(n)
    assert catenary.tension_axis(2) == [10, 10000]


@pytest.mark.parametrize("options", [
    {"h_kn": "10"}, {"depth_m": []}, {"refine": "false"}, {"max_cells": True},
    {"max_cells": math.nan}, {"angle_tol": math.inf}, {"fraction_tol": -1},
    {"fraction_tol": True}, {"angle_tol": None},
    {"fraction_tol": np.timedelta64(5, "ns")}, {"max_cells": np.timedelta64(5, "ns")},
])
def test_invalid_grid_controls(options):
    grid = dict(weight_kg_m=[100], ea_kn=[1e5], depth_m=[100], h_kn=[1000], length_m=[1000])
    with pytest.raises(ValueError, match=next(iter(options))):
        catenary.build_table(**{**grid, **options})


def test_only_grounded_cells_count_as_physical_checks(small):
    report = check(small, catenary.catenary_invariants())
    valid = sum(r["status"] == "ok" for r in small)
    for rule in ("fairlead tension at least H", "elastic not stiffer than inextensible",
                 "grounded length and span consistent"):
        assert report.checked[rule] == valid


def test_lift_off_cannot_mask_an_ok_row():
    table = catenary.build_table([100], [1e5], [100], [1000], [1000])
    table[0]["lifted_off"] = True
    table[0]["k_horizontal_kn_m"] = math.nan
    assert not check(table, catenary.catenary_invariants()).ok


def test_chart_ends_at_last_grounded_sample(tmp_path, monkeypatch):
    from matplotlib.axes import Axes
    from scripts.lookup import build_catenary_table as builder

    titles = []
    monkeypatch.setattr(Axes, "set_title", lambda self, label, **kw: titles.append(label))
    # H_lift = 0.0981 (1000² - 300²) / 600 = 148.785 kN, between grid nodes.
    table = catenary.build_table([10], [2e6], [300], [100, 200], [1000], refine=False)
    builder._chart(table, tmp_path / "plot.png")
    assert "last grounded" in titles[-1].lower()


@pytest.mark.parametrize("result", [
    "throw new Error('unrelated failure')",
    "return {result: {}}",
    "return {result: {fairlead_tension_kn: NaN}}",
])
def test_website_comparison_rejects_broken_tool(tmp_path, result):
    import shutil
    import subprocess

    from scripts.lookup import build_catenary_table as builder

    if not shutil.which("node"):
        pytest.skip("offline website check requires node")
    tool = tmp_path / "tool.js"
    tool.write_text("exports.compute = () => { " + result + " };", encoding="utf-8")
    table = [{"lifted_off": result.startswith("throw")}]
    data = tmp_path / "cells.json"
    data.write_text(json.dumps(table), encoding="utf-8")
    run = subprocess.run(["node", "-e", builder._NODE, "--", "compare", str(tool), str(data)],
                         capture_output=True, text=True)
    assert run.returncode != 0


def test_website_path_resolves_from_working_directory(tmp_path, monkeypatch):
    import subprocess
    from scripts.lookup import build_catenary_table as builder

    def run(args, **kwargs):
        if args[0] == "node":
            assert Path(args[2]) == tmp_path / "web/mcp-server/tools/mooring-catenary.js"
        return subprocess.CompletedProcess(args, 0, stdout="{}")

    monkeypatch.chdir(tmp_path)
    monkeypatch.setattr(subprocess, "run", run)
    builder._website(catenary.build_table([100], [1e5], [100], [1000], [1000]), Path("web"))


def test_builder_fails_on_website_disagreement(tmp_path, monkeypatch, small):
    from scripts.lookup import build_catenary_table as builder

    monkeypatch.setattr(builder.catenary, "build_table", lambda **kwargs: small)
    monkeypatch.setattr(builder, "_time_lookups", lambda table: {})
    monkeypatch.setattr(builder, "_website", lambda *args: {
        "lift_off_accepted": 1, "valid_refused": 0, "worst_rel": {"span_m": 0},
    })
    assert builder.main(["--out", str(tmp_path), "--docs", str(tmp_path),
                         "--no-chart", "--website", "web"]) == 1


@pytest.mark.parametrize("n", [True, -1, 0, math.nan, None, "2", []])
def test_timing_requires_positive_sample_count(small, n):
    from scripts.lookup import build_catenary_table as builder

    with pytest.raises(ValueError, match="n"):
        builder._time_lookups(small, n=n)


def test_weight_floor_and_single_cell_cap():
    # 1e-6 kN/m is the solver's inclusive lower weight limit.
    mass = 1e-3 / 9.81
    table = catenary.build_table([mass], [1e5], [50], [10], [60000],
                                 max_cells=1, fraction_tol=0, angle_tol=0)
    assert table[0]["fairlead_tension_kn"] == pytest.approx(10.00005)
    with pytest.raises(ValueError, match="weight_kg_m"):
        catenary.catenary_cell(mass * (1 - 1e-9), 1e5, 50, 10, 60000)


def test_timing_includes_ok_status_away_from_lift_off():
    from scripts.lookup import build_catenary_table as builder

    timing = builder._time_lookups(catenary.build_table(refine=False), n=20)
    assert timing["trusted_points_away_from_flags"] > 0
    assert timing["rel_error_fairlead_tension_max"] < 1e-12


@pytest.mark.parametrize("key", [
    "vertical_tension_kn", "span_m", "anchor_offset_m", "grounded_fraction",
    "fairlead_angle_deg", "k_horizontal_kn_m", "k_vertical_kn_m",
])
def test_negative_outputs_fail_even_without_neighbours(key):
    table = catenary.build_table([100], [5e5], [100], [1000], [1000])
    table[0][key] = -1.0
    assert not check(table, catenary.catenary_invariants()).ok
