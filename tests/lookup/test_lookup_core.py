"""Generic lookup-table behaviour on functions with known answers (c143 pilot)."""

from __future__ import annotations

import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.lookup import (
    MaxJump,
    Monotone,
    NoNaN,
    NotAbove,
    RowRule,
    check,
    lookup,
    read_csv,
    save,
    spread,
    sweep,
)


def plane(x, y, c=0.0):
    return {"z": 2.0 * x + 3.0 * y + c, "pass": x + y < 1.0}


def test_sweep_rows_hold_inputs_fixed_and_outputs():
    t = sweep(plane, {"x": [0.0, 1.0], "y": [0.0, 0.5, 1.0]}, {"c": 1.0}, flags=["pass"],
              refine=False)
    assert isinstance(t, list) and len(t) == 6
    assert t[0] == {"x": 0.0, "y": 0.0, "c": 1.0, "z": 1.0, "pass": True}
    assert t.inputs == ["x", "y"] and t.outputs == ["z"] and t.flags == ["pass"]


def test_lookup_is_exact_for_a_multilinear_function():
    t = sweep(plane, {"x": [0.0, 0.5, 1.0], "y": [0.0, 1.0]}, refine=False)
    r = lookup(t, {"x": 0.3, "y": 0.4})
    assert r.values["z"] == pytest.approx(2.0 * 0.3 + 3.0 * 0.4)
    # The unlisted bool output "pass" is a flag and flips inside this cell.
    assert r.flag_boundary == ["pass"] and not r.trusted
    # Asked for by name, the boolean is not interpolated either.
    rb = lookup(t, {"x": 0.3, "y": 0.4}, ["pass"])
    assert rb.bool_mix == ["pass"] and rb.values["pass"] is None and not rb.trusted


def test_lookup_flags_points_outside_the_grid_and_clamps():
    t = sweep(plane, {"x": [0.0, 1.0], "y": [0.0, 1.0]}, refine=False)
    r = lookup(t, {"x": 1.5, "y": 0.5})
    assert r.outside_grid == ["x"]
    assert r.values["z"] == pytest.approx(2.0 * 1.0 + 3.0 * 0.5)
    assert not r.trusted


def test_lookup_flags_a_cell_that_straddles_a_flag_boundary():
    t = sweep(plane, {"x": [0.0, 0.25, 0.5, 0.75, 1.0], "y": [0.0, 1.0]}, flags=["pass"],
              refine=False)
    assert lookup(t, {"x": 0.1, "y": 0.0}).flag_boundary == []
    assert lookup(t, {"x": 0.1, "y": 0.0}).flags == {"pass": True}
    assert lookup(t, {"x": 0.1, "y": 0.5}).flag_boundary == ["pass"]


def test_refinement_adds_midpoints_where_outputs_change_fast_and_respects_the_cap():
    step = lambda x: {"v": 0.0 if x < 0.37 else 1.0}  # noqa: E731
    t = sweep(step, {"x": [0.0, 0.5, 1.0]}, refine_tol={"v": 0.5}, max_passes=10,
              max_cells=50)
    xs = t.axes["x"]
    # Midpoints only bracket the step at 0.37; the smooth half is untouched.
    assert len(xs) > 3 and all(0.0 <= x <= 0.5 or x == 1.0 for x in xs)
    gap = min(b - a for a, b in zip(xs, xs[1:]) if a < 0.37 <= b)
    assert gap == pytest.approx(0.5 / 2 ** t.meta["refine_passes"])
    capped = sweep(step, {"x": [0.0, 0.5, 1.0]}, refine_tol={"v": 0.5}, max_passes=50,
                   max_cells=6)
    assert len(capped) == 6 and capped.meta["refine_capped"] is True


def test_refinement_on_a_flag_flip_and_on_a_log_axis():
    f = lambda L: {"ok": L < 3.0}  # noqa: E731
    t = sweep(f, {"L": [1.0, 10.0]}, flags=["ok"], axis_scale={"L": "log"}, max_passes=1)
    assert t.axes["L"] == pytest.approx([1.0, math.sqrt(10.0), 10.0])


def test_spread_reports_min_and_max_over_neighbouring_cells():
    t = sweep(lambda x: {"v": x * x}, {"x": [0.0, 1.0, 2.0, 3.0, 4.0]}, refine=False)
    s = spread(t, {"x": 2.5}, "v")  # cell [2, 3] plus one node each side
    assert (s["min"], s["max"], s["cells"]) == (1.0, 16.0, 4)
    assert s["value"] == pytest.approx(6.5)
    s0 = spread(t, {"x": 2.5}, "v", ring=0)
    assert (s0["min"], s0["max"]) == (4.0, 9.0)


def test_spread_hold_keeps_a_held_axis_on_its_node():
    t = sweep(plane, {"x": [0.0, 1.0, 2.0], "y": [0.0, 1.0, 2.0]}, refine=False)
    s = spread(t, {"x": 1.0, "y": 1.0}, "z", ring=0, hold=("y",))
    assert (s["min"], s["max"]) == (5.0, 7.0)  # x in {1, 2} at y = 1 only


def test_check_reports_each_invariant_with_the_violating_cells():
    def f(x, y):
        z = x * (1 - y)
        if x == 2.0 and y == 0.5:
            z = 5.0  # planted bump: breaks monotone in x and in y, and the cap
        return {"z": z, "cap": 1.5 * x + 0.1, "w": math.nan if (x, y) == (1.0, 0.0) else 0.0}

    t = sweep(f, {"x": [0.0, 1.0, 2.0, 3.0], "y": [0.0, 0.5, 1.0]}, refine=False)
    rep = check(t, [
        Monotone("z", "x", "non_decreasing"),
        Monotone("z", "y"),
        NotAbove("z", "cap"),
        NoNaN(["w"]),
        RowRule("z non-negative", lambda r: r["z"] >= 0),
    ])
    assert rep.counts() == {
        "z non_decreasing in x": 1, "z non_increasing in y": 1,
        "z not above cap": 1, "no NaN": 1, "z non-negative": 0,
    }
    mono_x = [v for v in rep.violations if v.invariant == "z non_decreasing in x"][0]
    assert mono_x.cells == [{"x": 2.0, "y": 0.5}, {"x": 3.0, "y": 0.5}]
    assert {"x": 1.0, "y": 0.0} in rep.cells()


def test_max_jump_skips_recorded_boundaries():
    f = lambda x: {"v": 0.0 if x < 0.5 else 10.0, "edge": x >= 0.5, "w": 0.0 if x < 0.7 else 9.0}  # noqa: E731,E501
    t = sweep(f, {"x": [0.0, 0.25, 0.5, 0.75, 1.0]}, flags=["edge"], refine=False)
    rep = check(t, [MaxJump("v", "x", 1.0, boundaries=["edge"]),
                    MaxJump("w", "x", 1.0, boundaries=["edge"])])
    assert rep.counts() == {"v jump in x <= 1": 0, "w jump in x <= 1": 1}


def test_save_writes_csv_and_parquet_and_reads_back(tmp_path):
    t = sweep(plane, {"x": [0.0, 0.1], "y": [0.2, 0.3]}, {"c": 0.5}, flags=["pass"],
              refine=False)
    paths = save(t, tmp_path / "plane")
    assert paths["csv"].exists() and paths["meta"].exists()
    pytest.importorskip("pyarrow")
    assert paths["parquet"].exists()
    back = read_csv(paths["csv"])
    assert list(back) == list(t)  # floats round-trip exactly through repr
    assert lookup(back, {"x": 0.05, "y": 0.25}).values == lookup(t, {"x": 0.05, "y": 0.25}).values


# Issue #6170: a non-finite coordinate must be refused, not interpolated to NaN
# and reported as trusted.
@pytest.mark.parametrize("bad", [math.nan, math.inf, -math.inf])
@pytest.mark.parametrize("axis", ["x", "y"])
def test_lookup_refuses_a_non_finite_coordinate_naming_the_axis(bad, axis):
    t = sweep(plane, {"x": [0.0, 0.5, 1.0], "y": [0.0, 1.0]}, refine=False)
    point = {"x": 0.3, "y": 0.4, axis: bad}
    with pytest.raises(ValueError, match=f"'{axis}'"):
        lookup(t, point)
    with pytest.raises(ValueError, match=f"'{axis}'"):
        spread(t, point, "z")


def test_lookup_refuses_nan_on_a_single_node_axis():
    t = sweep(plane, {"x": [0.0, 1.0], "y": [0.5]}, refine=False)
    with pytest.raises(ValueError, match="'y'"):
        lookup(t, {"x": 0.5, "y": math.nan})


def test_lookup_accepts_numpy_scalars_and_rejects_numpy_nan():
    np = pytest.importorskip("numpy")
    t = sweep(plane, {"x": [0.0, 0.5, 1.0], "y": [0.0, 1.0]}, refine=False)
    r = lookup(t, {"x": np.float32(0.5), "y": np.int32(1)})
    assert r.values["z"] == pytest.approx(2.0 * 0.5 + 3.0 * 1.0)
    assert r.trusted
    assert spread(t, {"x": np.int64(0), "y": np.float64(0.0)}, "z")["value"] == 0.0
    with pytest.raises(ValueError, match="'x'"):
        lookup(t, {"x": np.float64("nan"), "y": np.int32(0)})


def test_lookup_still_raises_key_error_for_a_missing_axis():
    t = sweep(plane, {"x": [0.0, 1.0], "y": [0.0, 1.0]}, refine=False)
    with pytest.raises(KeyError):
        lookup(t, {"x": 0.5})


def _recip(x):
    return {"z": math.inf if x == 0.0 else 1.0 / x, "w": math.nan if x > 1.5 else x,
            "name": "a" if x < 1.0 else "b"}


def test_lookup_distrusts_a_mix_of_finite_and_infinite_or_nan_corners():
    t = sweep(_recip, {"x": [0.0, 1.0, 2.0]}, refine=False)
    r = lookup(t, {"x": 0.5}, ["z", "name"])
    assert math.isinf(r.values["z"]) and r.nonfinite_mix == ["z"] and not r.trusted
    r = lookup(t, {"x": 1.5}, ["w"])
    assert math.isnan(r.values["w"]) and r.nonfinite_mix == ["w"] and not r.trusted
    r = lookup(t, {"x": 0.0}, ["z"])  # at a node: inf is the value, not a mix
    assert r.trusted and math.isinf(r.values["z"])
    assert lookup(t, {"x": 1.5}, ["z"]).trusted  # text column not judged, finite z
    with pytest.raises(KeyError):
        lookup(t, {"x": 0.5}, ["missing"])


def test_lookup_check_must_name_a_function_in_the_lookup_package():
    t = sweep(plane, {"x": [0.0, 1.0], "y": [0.0, 1.0]}, refine=False)
    t.meta["lookup_check"] = "os:system"
    with pytest.raises(ValueError):
        lookup(t, {"x": 0.5, "y": 0.5})


def _screen(x):
    return {"ok": x < 1.5, "np_ok": np.bool_(x < 1.5), "v": x}


def test_boolean_outputs_are_not_interpolated(tmp_path):
    # Review round 3, point 3: a False/True cell must not come back as a truthy 0.5.
    t = sweep(_screen, {"x": [1.0, 2.0, 3.0]}, refine=False)
    for tab in (t, None):
        if tab is None:  # the same after a CSV reload
            save(t, tmp_path / "s")
            tab = read_csv(tmp_path / "s.csv")
        r = lookup(tab, {"x": 1.5}, ["ok", "np_ok", "v"])
        assert r.values["ok"] is None and r.values["np_ok"] is None
        assert r.bool_mix == ["ok", "np_ok"] and not r.trusted
        assert r.values["v"] == pytest.approx(1.5)
        r = lookup(tab, {"x": 2.5}, ["ok", "np_ok"])  # both corners False: a real False
        assert r.values["ok"] is False and r.values["np_ok"] is False and r.trusted
        r = lookup(tab, {"x": np.int32(1)}, ["ok"])  # at a node
        assert r.values["ok"] is True and r.trusted
        # A numeric output alone is not interpolated as a boolean, but the
        # flipping boolean outputs are flags of the table and mark the cell (#6527).
        rv = lookup(tab, {"x": 1.5}, ["v"])
        assert not rv.bool_mix and rv.flag_boundary == ["ok", "np_ok"] and not rv.trusted


# After-merge read of #6204: the release note must state only what shipped.
# Before #6204, ``lookup`` returned NaN marked trusted for a NaN coordinate but
# clamped an infinite one (untrusted, listed in ``outside_grid``), and ``spread``
# has no ``trusted`` field, so the note may not say both "returned NaN marked as
# trusted".
RELEASE_NOTE_6170 = (
    "- lookup (#6170): `lookup` and `spread` now raise `ValueError` naming the axis "
    "when a coordinate is NaN or infinite."
)


def _release_note_6170(root: Path) -> str:
    """Return the #6170 entry, whitespace-normalised, from its fragment or, once
    ``fold`` has moved it and deleted the fragment, from ``CHANGELOG.md``."""
    fragment = root / "changelog.d" / "6170-lookup-non-finite.md"
    if fragment.exists():
        text = fragment.read_text(encoding="utf-8")
    else:
        lines = (root / "CHANGELOG.md").read_text(encoding="utf-8").splitlines()
        starts = [i for i, line in enumerate(lines) if line.startswith("- lookup (#6170):")]
        assert len(starts) == 1, f"expected one #6170 entry in CHANGELOG.md, found {len(starts)}"
        entry = [lines[starts[0]]]
        for line in lines[starts[0] + 1:]:
            if not line.startswith((" ", "\t")) or not line.strip():
                break
            entry.append(line)
        text = "\n".join(entry)
    return " ".join(text.split())


def test_release_note_6170_states_only_the_shipped_behaviour():
    root = Path(__file__).resolve().parents[2]
    assert _release_note_6170(root) == RELEASE_NOTE_6170
    t = sweep(plane, {"x": [0.0, 0.5, 1.0], "y": [0.0, 1.0]}, refine=False)
    for bad in (math.nan, math.inf, -math.inf):
        for call in (lambda p: lookup(t, p), lambda p: spread(t, p, "z")):
            with pytest.raises(ValueError, match="'x'"):
                call({"x": bad, "y": 0.4})


@pytest.mark.parametrize("wording, matches", [
    ("now raise `ValueError` naming the axis\n  when a coordinate is NaN or infinite.", True),
    ("now   raise `ValueError` naming the axis when\n\ta coordinate is NaN or infinite.", True),
    ("never raise `ValueError` naming the axis\n  when a coordinate is NaN or infinite.", False),
    ("now raise `ValueError` naming the axis\n  when a coordinate is NaN.", False),
])
@pytest.mark.parametrize("folded", [False, True])
def test_release_note_6170_check_rejects_a_changed_claim(tmp_path, wording, matches, folded):
    entry = f"- lookup (#6170): `lookup` and `spread` {wording}\n"
    (tmp_path / "changelog.d").mkdir()
    if folded:
        (tmp_path / "CHANGELOG.md").write_text(
            "# Changelog\n\n## [Unreleased]\n\n- other (#1): x.\n" + entry + "- next (#2): y.\n",
            encoding="utf-8")
    else:
        (tmp_path / "changelog.d" / "6170-lookup-non-finite.md").write_text(entry, encoding="utf-8")
    assert (_release_note_6170(tmp_path) == RELEASE_NOTE_6170) is matches


def test_lookup_coordinates_and_ring_are_numeric():
    t = sweep(plane, {"x": [0, 1], "y": [0, 1]}, refine=False)
    for bad in (True, np.bool_(False), "1", None, ""):
        with pytest.raises(ValueError, match="x"):
            lookup(t, {"x": bad, "y": 0})
        with pytest.raises(ValueError, match="x"):
            spread(t, {"x": bad, "y": 0}, "z")
    for ring in (-1, True, 1.5):
        with pytest.raises(ValueError, match="ring"):
            spread(t, {"x": 0, "y": 0}, "z", ring=ring)


def test_spread_keeps_unbounded_endpoints():
    t = sweep(_recip, {"x": [0.]}, refine=False)
    band = spread(t, {"x": 0}, "z")
    assert band["min"] == band["max"] == math.inf


def test_meta_only_selects_a_registered_check():
    t = sweep(_recip, {"x": [0.]}, refine=False)
    t.meta["lookup_check"] = "digitalmodel.lookup.table:spread"
    with pytest.raises(ValueError, match="lookup_check"):
        lookup(t, {"x": 0}, ["z"])
