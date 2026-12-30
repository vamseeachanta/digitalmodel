"""Counterexamples using the synthetic drawing and its matching register."""

import datetime
import json
import math

import numpy as np
import pytest

from digitalmodel.drilling_riser.stackup_drawing import reconcile, render
from digitalmodel.drilling_riser.stackup_drawing.reconcile import _check_totals
from digitalmodel.drilling_riser.stackup_drawing.render import ElevationTransform, Layout
from digitalmodel.drilling_riser.stackup_drawing.schema import NOT_FOUND, StackupDrawingSpec
from digitalmodel.drilling_riser.stackup_drawing.workflow import router

from .conftest import row_cell


def _set(spec, index, **fields):
    """Keep composite design-data entries consistent with a changed component."""
    c = spec.components[index - 1]
    for field, value in fields.items():
        setattr(c, field, value)
        path = f"components.{c.id}.{field}"
        for item in spec.design_data:
            if path in item.values:
                item.values[path]["value"] = value


def _ref(spec, name, value):
    ref = spec.reference_totals[name]
    ref.value = value
    if ref.design_data_id:
        spec.design_item(ref.design_data_id).value = value


@pytest.mark.parametrize("count", [3.5, 0, -1])
@pytest.mark.parametrize("tensioner", [False, True])
def test_counts_must_be_positive_whole_numbers(spec, svg, count, tensioner):
    if tensioner:
        spec.tensioner_system.count = spec.design_item("D-16").value = count
    else:
        _set(spec, 8, count=count)
    assert spec.validate()
    assert reconcile(spec, svg)["result"] == "fail"
    with pytest.raises(ValueError, match="count"):
        render(spec)


@pytest.mark.parametrize("wall", [-1, 0, 18, 20])
def test_positive_conductor_bore(spec, wall):
    _set(spec, 19, wall_thickness_in=wall)
    with pytest.raises(ValueError, match="wall"):
        render(spec)


@pytest.mark.parametrize("wall", [11, 22.225])
def test_main_tube_bore(spec, svg, wall):
    spec.design_item("D-07").value = wall
    for c in spec.components:
        if getattr(c.provenance.get("wall_thickness_in"), "design_data_id", None) == "D-07":
            c.wall_thickness_in = wall
    assert spec.validate()
    with pytest.raises(ValueError, match="wall"):
        render(spec)
    assert reconcile(spec, svg)["checks"]["d_totals"]["status"] == "fail"


def test_buoyancy_must_fit_around_pipe(spec):
    spec.design_item("D-09").value = spec.components[9].buoyancy_od_in = 16
    with pytest.raises(ValueError, match="buoyancy"):
        render(spec)


@pytest.mark.parametrize("value", [None, NOT_FOUND])
@pytest.mark.parametrize("index,field", [(8, "count"), (8, "top_el_m"), (6, "top_el_m"),
                                         (14, "top_el_m"), (16, "bottom_el_m")])
def test_unavailable_geometry_cannot_pass(spec, value, index, field):
    setattr(spec.components[index - 1], field, value)
    report = reconcile(spec, render(spec))
    assert report["checks"]["d_totals"]["status"] == "fail"


@pytest.mark.parametrize("value", [None, NOT_FOUND])
@pytest.mark.parametrize("field", ["msl_el_m", "drill_floor_el_m"])
def test_required_datums(spec, svg, field, value):
    setattr(spec.datums, field, value)
    assert reconcile(spec, svg)["result"] == "fail"
    with pytest.raises(ValueError, match=field):
        render(spec)


@pytest.mark.parametrize("field", ["mudline_el_m", "air_gap_m", "water_depth_m",
                                    "sheave_el_m", "sheave_radius_m"])
@pytest.mark.parametrize("value", [None, NOT_FOUND])
def test_missing_dimensions_leave_open_checks(spec, field, value):
    sheave = field.startswith("sheave")
    setattr(spec.tensioner_system if sheave else spec.datums, field, value)
    svg = render(spec)
    if sheave:
        assert 'data-role="tensioner"' not in svg
    elif field == "mudline_el_m":
        assert 'data-datum="mudline_el_m"' not in svg
    else:
        assert f'data-field="datums.{field}">n/a' in svg
    report = reconcile(spec, svg)
    assert report["result"] == "pass_with_open_items", report["checks"]


@pytest.mark.parametrize("status", ["unresolved", "opeen", None, ""])
def test_uncertain_review_status_stays_visible(spec, status):
    spec.data_conflicts[0]["status"] = status
    svg = render(spec)
    assert 'data-review="data_conflicts[0]"' in svg
    assert 'data-review="gaps[0]"' in svg
    assert reconcile(spec, svg)["result"] == "pass"


@pytest.mark.parametrize("basis", ["derived", "assumed"])
def test_residual_basis(spec, basis):
    spec.reference_totals["closure_residual_m"].basis = basis
    if basis == "assumed":
        item = spec.design_item("D-23")
        item.source_class = basis
        item.note = spec.design_item("D-19").note
    svg = render(spec)
    assert f"(not established: {basis})" in svg and "source-flagged" not in svg
    # The fixture residual is 0 m: closure holds without the flag's evidence.
    assert reconcile(spec, svg)["result"] == "pass"


@pytest.mark.parametrize("name", ["px_per_m", "condensed_height"])
@pytest.mark.parametrize("value", [0, -1, math.nan, math.inf])
def test_scale_limits(spec, name, value):
    with pytest.raises(ValueError, match=name):
        render(spec, Layout(**{name: value}))


def test_short_run_keeps_true_scale_and_rejects_zero_span(spec):
    run = spec.components[7]
    spec.components = [run]
    run.count, run.top_el_m, run.bottom_el_m = 2, -10, -55.72
    transform = ElevationTransform.build(spec, Layout())
    assert transform.y(-55.72) - transform.y(-10) == pytest.approx(45.72 * 6.5)
    run.bottom_el_m = -10
    with pytest.raises(ValueError, match="span"):
        ElevationTransform.build(spec, Layout())


def test_short_joint_precision(spec):
    _set(spec, 14, joint_length_m=.6, top_el_m=-1478.7, bottom_el_m=-1479.3)
    _ref(spec, "riser_length_ufj_lfj_m", 1500.7)
    svg = render(spec)
    assert ">1.97<" in row_cell(svg, spec.components[13].id, "qty_len")
    assert reconcile(spec, svg)["result"] == "pass"
    assert reconcile(spec, svg.replace(">1.97<", ">2<"))["result"] == "fail"


def test_landing_overlap_is_not_extra_length(spec):
    _set(spec, 1, top_el_m=23, joint_length_m=1)
    _set(spec, 16, bottom_el_m=-1498, joint_length_m=13)
    spec.components[15].nested_in = spec.components[16].id
    _ref(spec, "rkb_node_above_mudline_m", 1523)
    report = reconcile(spec, render(spec))["checks"]["d_totals"]
    assert report["values"]["closure_residual_m"] == -2
    assert report["values"]["sum_elevation_spans_m"] == 1523
    assert report["status"] == "fail"


def test_count_part_above_mudline_once(spec):
    _set(spec, 17, bottom_el_m=-1499, joint_length_m=3)
    report = reconcile(spec, render(spec))["checks"]["d_totals"]
    # Conductor from -1497 overlaps 2 m and contributes the last metre.
    assert report["values"]["sum_component_lengths_m"] == 1525
    assert report["status"] == "pass"


@pytest.mark.parametrize("suffix", ["", "_workbook"])
def test_offset_sign(spec, suffix):
    if suffix:
        for key in ("tj_ib_tensioned_m", "tj_ib_mid_stroke_m", "tj_offset_from_mid_m"):
            spec.reference_totals[key + suffix] = spec.reference_totals.pop(key)
    _ref(spec, "tj_offset_from_mid_m" + suffix, -.18)
    assert reconcile(spec, render(spec))["checks"]["d_totals"]["status"] == "fail"


def _swap(svg, first, second):
    assert first in svg and second in svg
    return svg.replace(first, "TEMP").replace(second, first).replace("TEMP", second)


def test_axis_heading(spec, svg):
    changed = svg.replace("<tspan>ft</tspan></text>", "<tspan>m</tspan></text>", 1)
    assert changed != svg and reconcile(spec, changed)["result"] == "fail"


def test_axis_label_positions(spec, svg):
    changed = _swap(svg, 'y="444.3" class="tick-lbl"', 'y="379.3" class="tick-lbl"')
    assert reconcile(spec, changed)["result"] == "fail"


def test_title_values_stay_under_their_headings(spec, svg):
    changed = _swap(svg, 'x="22" y="2110.69"', 'x="419.5" y="2110.69"')
    assert reconcile(spec, changed)["result"] == "fail"


def test_each_pivot_cites_its_own_elevation(spec, svg):
    changed = _swap(svg, "D-19", "D-20")
    assert reconcile(spec, changed)["checks"]["f_design_data"]["status"] == "fail"


def test_input_collision_preserves_history(spec_text, tmp_path):
    path = tmp_path / "case_stackup_spec.json"
    original = json.dumps(dict(json.loads(spec_text), revision_history=["A", "B"]))
    path.write_text(original)
    with pytest.raises(ValueError, match="input"):
        router({"_config_file_path": str(tmp_path / "case.yml"),
                "riser_stackup_drawing": {"spec": path.name, "output_dir": "."}})
    assert path.read_text() == original and list(tmp_path.iterdir()) == [path]


# After-merge read of #9142, point 1: a missing joint length leaves the length
# sum open but must not hide the independent UFJ-LFJ length check.
# UFJ top 22 m, LFJ top -1478.5 m: 22 - (-1478.5) = 1500.5 m; 1500.5 - 1200 = 300.5 m.
@pytest.mark.parametrize("value", [None, NOT_FOUND])
def test_missing_joint_length_keeps_ufj_lfj_check(spec, value):
    _set(spec, 8, joint_length_m=value)
    _ref(spec, "riser_length_ufj_lfj_m", 1200)
    report = reconcile(spec, render(spec))
    totals = report["checks"]["d_totals"]
    assert report["result"] == "fail"
    assert "UFJ-LFJ length 1500.5000 m != 1200 (synthetic fixture)" in totals["failures"]
    assert totals["values"]["riser_length_ufj_top_to_lfj_top_m"] == 1500.5
    assert "sum_component_lengths_m" not in totals["values"]


def test_fully_missing_joint_length_column_stays_open(spec):
    for c in spec.components:
        c.joint_length_m = NOT_FOUND
        for item in spec.design_data:
            item.values.pop(f"components.{c.id}.joint_length_m", None)
    report = reconcile(spec, render(spec))
    totals = report["checks"]["d_totals"]
    assert report["result"] == "pass_with_open_items", totals
    assert totals["values"]["riser_length_ufj_top_to_lfj_top_m"] == 1500.5
    # 25 - (-1500) = 1525 m of elevation span above the mudline.
    assert totals["values"]["sum_elevation_spans_m"] == 1525
    _ref(spec, "rkb_node_above_mudline_m", 1524)
    assert reconcile(spec, render(spec))["result"] == "fail"


# Point 2: an assumed or derived residual has no establishing source, so it
# cannot excuse a nonzero closure residual (1523 - 1525 = -2 m).
@pytest.mark.parametrize("basis", ["assumed", "derived"])
def test_unestablished_residual_cannot_pass_closure(spec, basis):
    _set(spec, 1, top_el_m=23, joint_length_m=1)
    _set(spec, 16, bottom_el_m=-1498, joint_length_m=13)
    spec.components[15].nested_in = spec.components[16].id
    _ref(spec, "rkb_node_above_mudline_m", 1523)
    _ref(spec, "stackup_length_m", 1523)
    _ref(spec, "closure_residual_m", -2)
    spec.reference_totals["closure_residual_m"].basis = basis
    if basis == "assumed":
        item = spec.design_item("D-23")
        item.source_class = "assumed"
        item.note = spec.design_item("D-19").note
    assert spec.validate() == []
    svg = render(spec)
    assert f"(not established: {basis})" in svg
    report = reconcile(spec, svg)
    totals = report["checks"]["d_totals"]
    assert totals["values"]["closure_residual_m"] == -2
    assert report["result"] == "pass_with_open_items", totals
    assert any("closure not established" in item for item in totals["open_items"])
    assert not any("source's own flag" in n for n in totals["notes"])



# Round 3, point 1: the residual's basis may be omitted (the schema then
# defaults it to "workbook"), but its design-data item D-23 is still
# source_class "assumed" with no establishing reference. The item's class,
# not the default basis, decides: closure stays open (1523 - 1525 = -2 m).
@pytest.mark.parametrize("omit_basis", [True, False], ids=["omitted", "workbook"])
def test_assumed_item_residual_cannot_pass_closure(spec, omit_basis):
    _set(spec, 1, top_el_m=23, joint_length_m=1)
    _set(spec, 16, bottom_el_m=-1498, joint_length_m=13)
    spec.components[15].nested_in = spec.components[16].id
    _ref(spec, "rkb_node_above_mudline_m", 1523)
    _ref(spec, "stackup_length_m", 1523)
    _ref(spec, "closure_residual_m", -2)
    item = spec.design_item("D-23")
    item.source_class = "assumed"
    item.note = spec.design_item("D-19").note
    data = spec.to_dict()
    ref = data["reference_totals"]["closure_residual_m"]
    if omit_basis:
        del ref["basis"]
    else:
        ref["basis"] = "workbook"
    ref["source"] = "unverified design assumption"
    spec = StackupDrawingSpec.from_json(json.dumps(data))
    assert spec.reference_totals["closure_residual_m"].basis == "workbook"
    assert spec.validate() == []
    svg = render(spec)
    assert "(not established: assumed)" in svg
    assert "(source-flagged)" not in svg
    report = reconcile(spec, svg)
    totals = report["checks"]["d_totals"]
    assert totals["values"]["closure_residual_m"] == -2
    assert report["result"] == "pass_with_open_items", totals
    assert any("closure not established" in m for m in totals["open_items"])
    assert not any("source's own flag" in n for n in totals["notes"])



def test_unestablished_basis_domain(spec):
    # Fixture: D-23 is an owner decision, basis workbook -> established.
    assert spec.unestablished_basis("closure_residual_m") is None
    assert spec.unestablished_basis("no_such_total") is None
    spec.design_item("D-23").source_class = "assumed"
    assert spec.unestablished_basis("closure_residual_m") == "assumed"
    spec.reference_totals["closure_residual_m"].basis = "adapter"
    assert spec.unestablished_basis("closure_residual_m") == "adapter"
    for bad in (None, 1, True, b"closure_residual_m"):
        with pytest.raises(TypeError):
            spec.unestablished_basis(bad)


def _totals(spec):
    res = {"d_totals": {"status": "pass", "failures": [], "notes": [], "open_items": []}}

    def fail(k, msg):
        res[k]["status"] = "fail"
        res[k]["failures"].append(msg)

    def open_item(k, msg):
        if res[k]["status"] == "pass":
            res[k]["status"] = "not_established"
        res[k]["open_items"].append(msg)

    _check_totals(spec, res, fail, lambda k, msg: None, open_item)
    return res["d_totals"]


_REFUSED = [True, np.bool_(True), np.ma.masked, math.nan, math.inf, np.timedelta64(5, "s"),
            datetime.timedelta(seconds=5), datetime.datetime(2026, 1, 1), 1 + 0j, "12a"]


@pytest.mark.parametrize("value", _REFUSED, ids=repr)
@pytest.mark.parametrize("target", ["joint_length_m", "top_el_m", "residual", "datum"])
def test_totals_refuse_values_outside_domain(spec, value, target):
    if target == "residual":
        spec.reference_totals["closure_residual_m"].value = value
    elif target == "datum":
        spec.datums.water_depth_m = value
    else:
        setattr(spec.components[7], target, value)
    totals = _totals(spec)
    assert totals["status"] == "fail"
    assert any(f.startswith("input refused") for f in totals["failures"]), totals


@pytest.mark.parametrize("count", [np.int64(3), np.float64(3.0), 3])
def test_totals_accept_numpy_numbers(spec, count):
    spec.components[7].count = count
    spec.components[7].joint_length_m = np.float64(22.86)
    assert _totals(spec)["status"] == "pass"


@pytest.mark.parametrize("count", [np.int64(0), 2.5, np.float64(-1)])
def test_totals_refuse_bad_counts(spec, count):
    spec.components[7].count = count
    assert _totals(spec)["status"] == "fail"
