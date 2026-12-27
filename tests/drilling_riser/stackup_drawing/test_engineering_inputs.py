"""Counterexamples using the synthetic drawing and its matching register."""

import json
import math

import pytest

from digitalmodel.drilling_riser.stackup_drawing import reconcile, render
from digitalmodel.drilling_riser.stackup_drawing.render import ElevationTransform, Layout
from digitalmodel.drilling_riser.stackup_drawing.schema import NOT_FOUND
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
    assert f"({basis})" in svg and "source-flagged" not in svg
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
