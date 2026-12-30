"""Hand values for the W5 channel readers (no OrcaFlex: results come from ``fake_orcaflex``).

Every extraction must also satisfy ``missing_channels``, the completeness rule the campaign applies to it.
"""

from __future__ import annotations

from types import SimpleNamespace

import numpy as np
import pytest

from digitalmodel.drilling_riser.global_model import hang_off as ho
from digitalmodel.drilling_riser.global_model import orcaflex_run as orun
from digitalmodel.drilling_riser.global_model import w5_channels as w5
from digitalmodel.drilling_riser.global_model.build import HANG_OFF_SPRING
from digitalmodel.drilling_riser.global_model.events import LMRP_LINE

from .fake_orcaflex import LOAD_KEYS, LOADS, OFX, FakeModel, FakeObject
from .test_nonlinear_vessel_foundation import _foundation
from .test_open_water import ow  # noqa: F401 - fixture

T = [10.0, 11.0, 12.0, 13.0]
TE = [100.0, 130.0, 90.0, 110.0]
M = [5.0, 1.0, 2.0, 9.0]
NODES, MIDS = [0.0, 10.0, 20.0], [5.0, 15.0]


@pytest.fixture(autouse=True)
def _fake_api(monkeypatch):
    monkeypatch.setattr(orun, "_api", lambda: OFX)  # main_period asks for it


def _ranges():
    """Node results on the node grid, tensions on the segment mid-points: OrcaFlex uses two grids."""
    out = {k: (NODES, [1.0, 2.0, 3.0], [4.0, 5.0, 6.0]) for k in ("Bend moment", "Max von Mises stress", "Shear force")}
    out |= {k: (MIDS, [7.0, 8.0], [9.0, 10.0]) for k in ("Effective tension", "Wall tension")}
    return out | {"Z": (NODES, [-x for x in NODES])}


def _line(name, *, static=None, history=None):
    base = {k: [v] * 4 for k, v in LOADS.items()} | {"Effective tension": TE, "Bend moment": M, "Ez angle": [0.5, -2.0, 1.0, 0.0]}
    return FakeObject(name, static={**LOADS, "Ez angle": 1.5, **(static or {})}, history={**base, **(history or {})},
                      ranges=_ranges())


def _segment_jump(node, below, above):
    """Tension along a line with a step at the arc length ``node`` (a lumped node weight)."""
    def value(extra):
        if isinstance(extra, str):
            return below if extra == "A" else above
        assert extra[0] == "arc" and extra[1] != node, "read beside the node, not on it"
        return below if extra[1] < node else above
    return value


def _common():
    axes = {"X": 12.1, "Y": 0.2, "Z": 6.2, "Rotation 3": 0.3}
    return [FakeObject("SlipJoint", "Constraint", static={"z": -0.4}, history={"z": [0.0, 1.0, -1.0, 0.0]}),
            FakeObject("TensionRing", "6D buoy", static=axes, history={k: [v, v + 2.0, v, v + 2.0] for k, v in axes.items()}),
            FakeObject("Vessel", "Vessel", InitialX=12.0, InitialY=-3.0,
                       history={"X": [0.0, 5.0, 10.0, 15.0], "Y": [0.0] * 4}),
            FakeObject("Tensioner1", "Winch", static={"Tension": 625.0}, history={"Tension": [600.0, 650.0, 625.0, 625.0]}),
            FakeObject("GuideWinch", "Winch")]


def _drilling_model(**stack):
    return FakeModel(_line("InnerBarrel"), _line("Riser"), _line("Stack", **stack), _line("Conductor"), *_common(), times=T)


# ---------------------------------------------------------------- drilling riser
def test_static_channels_of_the_drilling_riser(spec):
    """The stack runs up from the datum: the 9 m BOP, then the LMRP, so the connector is at arc 9 m."""
    doc = w5.extract(_drilling_model(static={"Effective tension": _segment_jump(9.0, 500.0, 700.0),
                                             "Wall tension": _segment_jump(9.0, 520.0, 720.0)}), spec, "statics", OFX)
    assert w5.missing_channels(doc, foundation=False) == []
    assert set(doc["points"]) == {"ufj", "riser_top", "lfj", "stack:datum", "stack:BOP|LMRP", "stack:top"}
    assert doc["points"]["riser_top"] == {"line": "Riser", "static": LOAD_KEYS}
    assert doc["points"]["ufj"] == {"line": "InnerBarrel", "static": {**LOAD_KEYS, "ez_angle_deg": 1.5}}
    joint = doc["points"]["stack:BOP|LMRP"]["static"]
    assert (joint["te"], joint["te_above"], joint["tw"], joint["tw_above"]) == (500.0, 700.0, 520.0, 720.0)
    assert (doc["points"]["stack:datum"]["static"]["te"], doc["points"]["stack:top"]["static"]["te"]) == (500.0, 700.0)
    assert doc["stroke"] == {"static": -0.4}
    assert doc["ring"] == {"static": {"x": 12.1, "y": 0.2, "z": 6.2, "yaw_deg": 0.3}}
    assert doc["tensioners"] == {"Tensioner1": {"static": 625.0}}
    assert doc["vessel"] == {"static": {"x": 12.0, "y": -3.0}}
    assert doc["contents"] == {"density_kg_m3": 1500.0, "pressure_ref_z_m": 21.0}
    assert "time" not in doc


def test_range_graphs_keep_each_result_on_its_own_grid(spec):
    static = w5.extract(_drilling_model(), spec, "statics", OFX)["range_graphs"]["Riser"]
    assert static["arc_m"] == NODES and static["arc1_m"] == MIDS and static["z_m"] == [0.0, -10.0, -20.0]
    assert static["te"] == [7.0, 8.0] and static["m"] == [1.0, 2.0, 3.0]
    assert static["axis_of"] == {"z_m": "arc_m", "te": "arc1_m", "tw": "arc1_m", "m": "arc_m", "vm": "arc_m"}
    dyn = w5.extract(_drilling_model(), spec, "dynamics", OFX)["range_graphs"]["Stack"]
    assert (dyn["te_min"], dyn["te_max"], dyn["m_max"]) == ([7.0, 8.0], [9.0, 10.0], [4.0, 5.0, 6.0])
    assert "m_min" not in dyn and dyn["axis_of"]["te_min"] == "arc1_m"


@pytest.mark.parametrize("analysis", ["statics", "dynamics"])
@pytest.mark.parametrize("line,var,values,expected", [
    ("Conductor", "m", [100, 200, 10000], 2.458540),
    ("Riser", "vm", [100000, 200000, 400000], 400 / 371.85),
])
def test_unmapped_envelope_cannot_borrow_midpoints(spec, analysis, line, var, values, expected):
    from digitalmodel.drilling_riser.postprocess.evaluate import evaluate_case

    doc = w5.extract(_drilling_model(), spec.model_copy(update={"foundation": _foundation()}), analysis, OFX)
    graph = doc["range_graphs"][line]
    key = var if analysis == "statics" else var + "_max"
    graph[key] = values
    cases = {None: {"channels": {"w5": doc}}}
    ctx = dict(wellhead_point="stack:datum", conductor_sections=[
        dict(name="upper", arc_from_m=0, arc_to_m=10, capacity_ft_kips=5000),
        dict(name="lower", arc_from_m=10, arc_to_m=20, capacity_ft_kips=3000)])
    row = (dict(id="CR-20", check_key="conductor_bending", limit=dict(wellhead_system_ft_kips=5250), unit="kN m")
           if var == "m" else dict(id="CR-07", check_key="von_mises", limit=dict(value=371.85), unit="MPa"))
    # At 20 m, 10000 kN m / (3000 ft-kips × 1.355818) or 400 MPa / 371.85 MPa.
    full = evaluate_case(cases, row, ctx)
    assert full.status == "FAIL" and full.u == pytest.approx(expected)
    assert not w5.missing_channels(doc, foundation=True)

    graph[key] = values[:-1]
    del graph["axis_of"][key]
    if var == "vm":
        del graph["arc_m"]  # z_m still names the missing node grid.
    assert evaluate_case(cases, row, ctx).status == "NOT_EVALUATED"
    assert f"range_graphs.{line}.{key}" in w5.missing_channels(doc, foundation=True)

    # Losing the entire map and node axis leaves three elevations (and
    # three conductor shears). The two midpoints cannot locate the peak.
    graph.pop("axis_of")
    graph.pop("arc_m", None)
    assert graph["arc1_m"] == MIDS and len(graph["z_m"]) == len(NODES)
    assert f"range_graphs.{line}.{key}" in w5.missing_channels(doc, foundation=True)
    assert evaluate_case(cases, row, ctx).status == "NOT_EVALUATED"
    if line == "Conductor":
        graph.pop("z_m")
        assert evaluate_case(cases, row, ctx).status == "NOT_EVALUATED"
        graph.pop(key)
        assert f"range_graphs.{line}.{key}" in w5.missing_channels(doc, foundation=True)
        assert evaluate_case(cases, row, ctx).status == "NOT_EVALUATED"


@pytest.mark.parametrize("var,kind", [("te", "min"), ("tw", "max"), ("zz_range", "sig")])
def test_mapping_table_cannot_default_to_the_only_remaining_grid(spec, var, kind):
    from digitalmodel.drilling_riser.postprocess.channels import MissingChannel, range_series

    doc = w5.extract(_drilling_model(), spec, "dynamics", OFX)
    key = f"{var}_{kind}"
    graph = doc["range_graphs"]["Riser"]
    graph["axis_of"][key] = "arc1_m"
    graph.pop(key, None)
    assert f"range_graphs.Riser.{key}" in w5.missing_channels(doc, foundation=False)
    graph[key] = np.array([100, 200], dtype=np.int32)
    del graph["axis_of"][key]
    del graph["arc_m"]
    with pytest.raises(MissingChannel, match=key):
        range_series(doc, "Riser", var, kind)
    assert f"range_graphs.Riser.{key}" in w5.missing_channels(doc, foundation=False)

    # A legacy graph without a mapping table really does have just one grid.
    doc["range_graphs"]["Riser"] = {"arc_m": MIDS, key: graph[key]}
    assert range_series(doc, "Riser", var, kind) == [(5, 100), (15, 200)]
    legacy = doc["range_graphs"]["Riser"]
    legacy["z_m"] = np.array([-5, -15], dtype=np.int32)
    assert range_series(doc, "Riser", var, kind) == [(5, 100), (15, 200)]
    for bad in (True, np.bool_(False), None, float("nan"), np.ma.masked, 1j,
                np.datetime64("2000-01-01"), np.timedelta64(1, "s"), "bad"):
        legacy["z_m"] = [-5, bad]
        with pytest.raises(MissingChannel, match=key):
            range_series(doc, "Riser", var, kind)


def test_equivalent_winch_needs_every_tension_sample(spec):
    spec.tensioners.representation = "vertical_force"
    model = _drilling_model()
    winch = model["Tensioner1"]
    winch.name = "TopTensioner"
    winch._history["Tension"] = [3000, 3100, 3200, 3800]
    doc = w5.extract(model, spec, "dynamics", OFX)
    stats = doc["tensioners"]["TopTensioner"]["stats"]
    assert stats["max"] == 3800 and stats["n"] == doc["time"]["samples"] == 4
    assert not w5.missing_channels(doc, foundation=False)
    stats.update(n=3, max=3200)
    assert "tensioners.TopTensioner" in w5.missing_channels(doc, foundation=False)
    winch._history["Tension"].pop()
    with pytest.raises(ValueError, match="TopTensioner"):
        w5.extract(model, spec, "dynamics", OFX)


@pytest.mark.parametrize("value", [None, float("nan")])
def test_equivalent_winch_requires_static_tension(spec, value):
    spec.tensioners.representation = "vertical_force"
    model = _drilling_model()
    winch = model["Tensioner1"]
    winch.name = "TopTensioner"
    doc = w5.extract(model, spec, "statics", OFX)
    for result in ({}, {"static": value}):
        doc["tensioners"]["TopTensioner"] = result
        assert "tensioners.TopTensioner" in w5.missing_channels(doc, foundation=False)
    winch._static["Tension"] = value
    with pytest.raises((TypeError, ValueError), match="TopTensioner"):
        w5.extract(model, spec, "statics", OFX)


@pytest.mark.parametrize("analysis", ["statics", "dynamics"])
def test_equivalent_winch_validates_original_samples_once(spec, analysis):
    spec.tensioners.representation = "vertical_force"
    model = _drilling_model()
    winch = model["Tensioner1"]
    winch.name = "TopTensioner"
    winch._static["Tension"] = np.int32(3000)
    winch._history["Tension"] = np.array([3000, 3100, 3200, 3800], dtype=np.int32)
    doc = w5.extract(model, spec, analysis, OFX)
    result = doc["tensioners"]["TopTensioner"]
    if analysis == "dynamics":
        assert len(winch.periods) == 1
        doc["time"]["samples"] = result["stats"]["n"] = np.int32(len(T))
    assert not w5.missing_channels(doc, foundation=False)

    for bad in (True, np.bool_(True), np.ma.masked, None, float("nan"), float("inf"),
                np.timedelta64(1, "s"), np.datetime64("2000-01-01"), 1j, "3000", "bad"):
        winch._static["Tension"] = bad
        winch._history["Tension"] = [3000, 3100, 3200, bad]
        with pytest.raises((ValueError, TypeError), match="TopTensioner"):
            w5.extract(model, spec, analysis, OFX)
        fields = result["stats"] if analysis == "dynamics" else result
        for name, value in fields.items():
            fields[name] = bad
            assert "tensioners.TopTensioner" in w5.missing_channels(doc, foundation=False)
            fields[name] = value


def test_equivalent_winch_requires_complete_statistics_and_times(spec):
    spec.tensioners.representation = "vertical_force"
    model = _drilling_model()
    winch = model["Tensioner1"]
    winch.name = "TopTensioner"
    doc = w5.extract(model, spec, "dynamics", OFX)
    summary = doc["tensioners"]["TopTensioner"]["stats"]
    for field in list(summary):
        value = summary.pop(field)
        assert "tensioners.TopTensioner" in w5.missing_channels(doc, foundation=False)
        summary[field] = value
    for field, bad in (("std", -1), ("mean", 0), ("max", 0)):
        value = summary[field]
        summary[field] = bad
        assert "tensioners.TopTensioner" in w5.missing_channels(doc, foundation=False)
        summary[field] = value
    for bad in (0, -1, 4.5, True, np.bool_(True), np.timedelta64(4, "s"), "4", None):
        doc["time"]["samples"] = summary["n"] = bad
        assert "tensioners.TopTensioner" in w5.missing_channels(doc, foundation=False)
    for history in ([], [1] * 5, [[1], [2], [3], [4]], np.ma.array(TE, mask=[0, 0, 0, 1])):
        winch._history["Tension"] = history
        with pytest.raises((ValueError, TypeError), match="TopTensioner"):
            w5.extract(model, spec, "dynamics", OFX)
    winch._history["Tension"] = TE
    for times in ([], [10, 11, 12, True], [10, 11, 12, "13"]):
        model._times = times
        with pytest.raises((ValueError, TypeError), match="SampleTimes"):
            w5.extract(model, spec, "dynamics", OFX)


def test_dynamic_channels_hold_coincident_rows(spec):
    m = _drilling_model()
    doc = w5.extract(m, spec, "dynamics", OFX)
    assert w5.missing_channels(doc, foundation=False) == []
    assert doc["time"] == {"start_s": 10.0, "end_s": 13.0, "samples": 4, "dt_s": 1.0}
    lfj = doc["points"]["lfj"]
    # mean of 100, 130, 90, 110 = 107.5; variance (56.25 + 506.25 + 306.25 + 6.25) / 4 = 218.75
    assert lfj["stats"]["te"] == pytest.approx({"min": 90.0, "max": 130.0, "mean": 107.5, "std": 218.75**0.5, "n": 4}, rel=1e-5)
    peak = next(r for r in lfj["extremes"] if (r["driver"], r["kind"]) == ("te", "max"))
    assert (peak["t"], peak["te"], peak["m"], peak["ez_angle_deg"]) == (11.0, 130.0, 1.0, -2.0)
    # (te, m): the chord from (90, 2) to (110, 9) is at 5.5 where te = 100, so the first sample (100, 5) is inside
    assert [r["t"] for r in lfj["tm_hull"]] == [11.0, 12.0, 13.0]
    assert "tm_hull" not in doc["points"]["riser_top"]
    assert doc["ring"]["stats"]["z"]["mean"] == pytest.approx(7.2) and doc["stroke"]["stats"]["min"] == -1.0
    assert doc["vessel"]["stats"]["x"]["max"] == 15.0
    assert list(doc["tensioners"]) == ["Tensioner1"] and doc["tensioners"]["Tensioner1"]["stats"]["max"] == 650.0
    assert "event_series" not in doc and set(m["InnerBarrel"].periods) == {("period", 1), ("period", "static state")}


def test_a_foundation_adds_the_conductor_top(spec):
    with_soil = spec.model_copy(update={"foundation": _foundation()})
    doc = w5.extract(_drilling_model(), with_soil, "dynamics", OFX)
    assert w5.missing_channels(doc, foundation=True) == []
    assert doc["points"]["conductor:top"]["line"] == "Conductor" and doc["points"]["conductor:top"]["tm_hull"]
    del doc["range_graphs"]["Conductor"]
    assert w5.missing_channels(doc, foundation=True) == ["range_graphs.Conductor"]


@pytest.mark.parametrize("analysis", ["statics", "dynamics"])
@pytest.mark.parametrize("length_ft,capacities", [(33.3, (5000, 3000)), (33.2, (3000, 5000))])
def test_extracted_conductor_boundary_uses_weaker_section(spec, analysis, length_ft, capacities):
    """W5 stores the shared node at 10.1498 m (down) or 10.1194 m (up)."""
    from digitalmodel.drilling_riser.postprocess.checks import FT_KIP_KNM
    from digitalmodel.drilling_riser.postprocess.evaluate import evaluate_case

    foundation = _foundation()
    boundary = length_ft * .3048
    foundation.sections[0].length_m = boundary
    foundation.sections[0].segment_length_m = boundary / 5
    nodes = [boundary * i / 5 for i in range(6)] + [boundary + 2 * i for i in range(1, 6)]
    mids = [(a + b) / 2 for a, b in zip(nodes, nodes[1:])]
    model = _drilling_model()
    model["Conductor"]._ranges = {
        "Z": (nodes, [-x for x in nodes]),
        "Shear force": (nodes, [10] * len(nodes)),
        "Effective tension": (mids, [50] * len(mids)),
        "Bend moment": (nodes, [100] * 5 + [4000 * FT_KIP_KNM] + [200] * 5),
    }
    doc = w5.extract(model, spec.model_copy(update={"foundation": foundation}), analysis, OFX)
    assert w5.missing_channels(doc, foundation=True) == []
    cases = {None: {"channels": {"w5": doc}}}
    row = dict(id="CR-20", check_key="conductor_bending", limit=dict(wellhead_system_ft_kips=5250), unit="ft-kips")
    sections = [
        dict(name="a", arc_from_m=0, arc_to_m=boundary, capacity_ft_kips=np.int32(capacities[0])),
        dict(name="b", arc_from_m=boundary, arc_to_m=foundation.depth_m, capacity_ft_kips=np.int32(capacities[1])),
    ]
    for order in (sections, sections[::-1]):
        ctx = dict(wellhead_point="stack:datum", conductor_sections=order)
        result = evaluate_case(cases, row, ctx)
        assert result.status == "FAIL", result.reason
        assert result.allowable == 3000
        assert result.u == pytest.approx(4000 / 3000)

    # The next distinct stored station inside the stronger section belongs to it alone.
    graph = doc["range_graphs"]["Conductor"]
    graph["arc_m"][5] = 10.1497 if length_ft == 33.3 else 10.1195
    result = evaluate_case(cases, row, ctx)
    assert result.status == "PASS" and result.u == pytest.approx(4000 / 5000)
    for bad in (-1e-7, True, np.bool_(True), np.ma.masked, None, np.nan, np.inf,
                np.timedelta64(1, "s"), np.datetime64("2000-01-01"), 1j, "bad"):
        graph["arc_m"][0] = bad
        assert evaluate_case(cases, row, ctx).status == "NOT_EVALUATED"
    graph.pop("arc_m")
    assert evaluate_case(cases, row, ctx).status == "NOT_EVALUATED"


def test_drift_off_series_are_sampled_once_a_second(spec):
    times = [0.5 * i for i in range(5)]  # 0, 0.5, 1, 1.5, 2 s
    ramp = [10.0 * i for i in range(5)]
    hist = {k: ramp for k in ("Effective tension", "Bend moment", "Ez angle", "X", "Y", "Z", "z")}
    m = FakeModel(*(FakeObject(n, history=hist) for n in ("Vessel", "InnerBarrel", "Riser", "Stack", "SlipJoint", "TensionRing")),
                  times=times)
    out = w5.event_series(m, spec, OFX)
    assert out["t"] == [0.0, 1.0, 2.0] and out["dt_s"] == 1.0
    channels = set(out) - {"t", "dt_s"}
    assert channels == {"vessel_x", "vessel_y", "ufj_angle_deg", "lfj_angle_deg", "stroke_m", "ring_z_m",
                        "riser_top_te_kn", "lfj_te_kn", "datum_m_knm", "datum_te_kn"}
    assert all(out[k] == [0.0, 20.0, 40.0] for k in channels)
    assert w5.event_series(m, spec, OFX, dt_s=0.5)["t"] == times


def _recoil_spec(spec):
    return spec.model_copy(update={"recoil": SimpleNamespace(stages=[{"duration_s": None, "tension_n": 1.0}])})


def test_recoil_summary_measures_lift_and_recontact(spec):
    """LMRP at -300, -297, -299, -299.5 m over a BOP that moves 0.1 m up at the last sample: lift 3 m at 11 s;
    the gap after the peak falls to -299.5 + 299.9 = 0.4 m."""
    m = FakeModel(FakeObject(LMRP_LINE, history={"Z": {"A": [-300.0, -297.0, -299.0, -299.5]}}),
                  FakeObject("Stack", history={"Z": {"B": [-300.0, -300.0, -300.0, -299.9]}}),
                  FakeObject("TensionRing", history={"Z": [6.0, 9.0, 5.5, 6.0]}), times=T)
    out = w5.recoil_summary(m, _recoil_spec(spec), OFX)
    assert out.pop("stages") == [{"duration_s": None, "tension_n": 1.0}]
    assert out == pytest.approx({"lmrp_lift_max_m": 3.0, "t_lift_max_s": 11.0, "clearance_min_after_release_m": 0.0,
                                 "clearance_min_after_peak_m": 0.4, "ring_z_range_m": 3.5})


def test_recoil_extraction_reads_the_lmrp_from_its_own_line(spec):
    """After the disconnect the stack line ends at the BOP top, so it has no BOP / LMRP connector point."""
    z = {"Z": [0.0, 1.0, 2.0, 3.0]}
    m = _drilling_model(history=z)
    m.objects.append(_line(LMRP_LINE, history=z))
    doc = w5.extract(m, _recoil_spec(spec), "dynamics", OFX)
    assert [k for k in doc["points"] if k.startswith("stack:")] == ["stack:datum", "stack:top"]
    assert doc["points"]["lmrp:bottom"]["line"] == doc["points"]["lmrp:top"]["line"] == LMRP_LINE
    assert doc["recoil"]["lmrp_lift_max_m"] == 3.0 and doc["event_series"]["t"] == T
    assert m["InnerBarrel"].periods[0] == ("span", 0.0, 3.0)


# ---------------------------------------------------------------- open-water riser
def _open_water_model():
    frame = {"X": 1.0, "Y": 2.0, "Z": 24.5}
    return FakeModel(_line("Upper"), _line("Riser"), _line("Stack"), _line("Conductor"),
                     FakeObject("TensionFrame", "3D buoy", static=frame, history={"X": TE, "Y": TE, "Z": [24.0, 25.0, 24.0, 23.0]}),
                     FakeObject("Vessel", "Vessel", InitialX=4.0, InitialY=0.0, static={"Z": {("vessel", (0.0, 0.0, 24.0)): 23.9}},
                                history={"X": TE, "Y": TE, "Z": {("vessel", (0.0, 0.0, 24.0)): [24.0, 23.0, 25.0, 24.0]}}),
                     FakeObject("TopTensioner", "Winch", static={"Tension": 1200.0}, history={"Tension": [1200.0, 1250.0, 1150.0, 1200.0]}),
                     times=T)


def test_open_water_static_channels(ow):  # noqa: F811
    doc = w5.extract_open_water(_open_water_model(), ow, "statics", OFX)
    assert w5.missing_channels(doc, foundation=False) == []
    # one point per riser boundary: below the rotary joint, the joints, four stress-joint steps, the EDP
    boundaries = [k for k in doc["points"] if k.startswith("riser:")]
    assert len(boundaries) == len(ow.riser) - 1 and boundaries[-1] == "riser:Stress joint 4|EDP"
    assert doc["stroke"]["static"] == pytest.approx(24.5 - 23.9)
    assert doc["frame"] == {"static": {"x": 1.0, "y": 2.0, "z": 24.5}} and doc["top_tension"] == {"static": 1200.0}
    assert doc["vessel"] == {"static": {"x": 4.0, "y": 0.0}}


def test_open_water_dynamic_channels(ow):  # noqa: F811
    """Stroke = frame minus vessel, sample by sample: 0, 2, -1, -1 m."""
    with_soil = ow.model_copy(update={"foundation": _foundation()})
    doc = w5.extract_open_water(_open_water_model(), with_soil, "dynamics", OFX)
    assert w5.missing_channels(doc, foundation=True) == []
    assert doc["stroke"]["stats"] == pytest.approx({"min": -1.0, "max": 2.0, "mean": 0.0, "std": 1.5**0.5, "n": 4}, rel=1e-5)
    assert doc["points"]["conductor:top"]["line"] == "Conductor" and doc["top_tension"]["stats"]["max"] == 1250.0


def test_open_water_points_follow_the_section_boundaries(ow):  # noqa: F811
    where = {name: (line, at, above) for name, line, at, _, above in w5.open_water_points(ow)}
    assert where["frame"][:2] == ("Upper", "A") and where["edp"][:2] == ("Riser", "B")
    assert where["riser:Riser joint|Stress joint 1"][1] == pytest.approx(286.0)
    line, below, above = where["stack:Tree|LRP"]  # the 4 m tree sits on the datum
    assert (line, below, above) == ("Stack", pytest.approx(3.999), pytest.approx(4.001))


def test_incomplete_open_water_documents_are_reported():
    doc = {"riser_kind": "open_water", "analysis": "dynamics", "points": {"edp": {}}}
    assert w5.missing_channels(doc, foundation=True) == [
        "points.frame", "points.rotary", "points.stack:*", "points.edp.tm_hull", "range_graphs.Upper",
        "range_graphs.Riser", "range_graphs.Stack", "range_graphs.Conductor", "frame", "top_tension", "stroke"]


def test_incomplete_hang_off_documents_are_reported():
    doc = {"riser_kind": "hang_off", "with_lmrp": True, "analysis": "dynamics", "points": {"ufj": {}}}
    assert w5.missing_channels(doc, foundation=False) == [
        "points.riser_top", "points.riser_bottom", "points.stack:*", "points.ufj.tm_hull", "range_graphs.InnerBarrel",
        "range_graphs.Riser", "range_graphs.Stack", "stroke", "ring", "top_load"]


def test_incomplete_drilling_documents_are_reported():
    doc = {"analysis": "dynamics", "points": {"ufj": {"stats": {}}, "stack:datum": {}},
           "range_graphs": {"InnerBarrel": {}, "Riser": {}, "Stack": {}}, "stroke": {}, "ring": {}, "tensioners": {}}
    assert w5.missing_channels(doc, foundation=False) == [
        "points.riser_top", "points.lfj", "points.ufj.ez_angle_deg", "points.stack:datum.tm_hull",
        "tensioners", "range_graphs.InnerBarrel.vm_max", "range_graphs.Riser.vm_max"]


# ---------------------------------------------------------------- hang-off
def _hang_off_model():
    ib = _line("InnerBarrel", static={"End GZ force": {"A": -1500.0}},
               history={"End GZ force": {"A": [-1500.0, -1700.0, -1200.0, -1500.0]}})
    spring = FakeObject(HANG_OFF_SPRING, "Link", static={"Tension": 2000.0}, history={"Tension": [2000.0, 2100.0, 1900.0, 2000.0]})
    return FakeModel(ib, _line("Riser"), _line("Stack"), spring, *_common(), times=T)


def test_hard_hang_off_puts_the_string_on_the_upper_flex_joint(spec):
    h = ho.hang_off_spec(spec, "hard", with_lmrp=True)
    doc = w5.extract_hang_off(_hang_off_model(), h, "statics", OFX)
    assert w5.missing_channels(doc, foundation=False) == []
    assert doc["top_load"] == {"static": {"total": 1500.0, "ufj": 1500.0, "spring": 0.0}}
    assert doc["stroke"] == {"static": -0.4} and doc["vessel"] == {"static": {"x": 12.0, "y": -3.0}}
    assert (doc["mode"], doc["with_lmrp"]) == ("hard", True)
    assert w5.hang_off_summary(_hang_off_model(), h, "statics", OFX) == pytest.approx({
        "ufj_angle_deg": 1.5, "riser_bottom_angle_deg": 1.5, "riser_von_mises_max_pa": 3000.0, "top_load_n": 1.5e6,
        "stroke_m": -0.4})


def test_soft_hang_off_adds_the_spring_to_the_load_on_the_vessel(spec):
    """Sample by sample: 1500 + 2000, 1700 + 2100, 1200 + 1900, 1500 + 2000 kN."""
    h = ho.hang_off_spec(spec, "soft", with_lmrp=False, stiffness_fraction=0.10, half_stroke_m=7.0)
    doc = w5.extract_hang_off(_hang_off_model(), h, "dynamics", OFX)
    assert w5.missing_channels(doc, foundation=False) == []
    total = doc["top_load"]["stats"]["total"]
    assert (total["min"], total["max"], total["mean"]) == (3100.0, 3800.0, 3475.0)
    assert "Stack" not in doc["range_graphs"] and doc["points"]["riser_bottom"]["tm_hull"]
    assert w5.hang_off_summary(_hang_off_model(), h, "dynamics", OFX) == pytest.approx({
        "ufj_angle_max_deg": 2.0, "riser_bottom_angle_max_deg": 2.0, "riser_von_mises_max_pa": 6000.0,
        "top_load_max_n": 3.8e6, "top_load_min_n": 3.1e6, "stroke_max_m": 1.0, "stroke_min_m": -1.0, "stroke_static_m": -0.4})


# ---------------------------------------------------------------- pure helpers
def test_hull_recomputes_the_resultant_moment_when_it_is_absent():
    """3-4-5 and 6-8-10: the resultants are 5 and 10."""
    rows = w5.tm_hull_rows([0.0, 1.0], {"te": [1.0, 2.0], "mx": [3.0, 6.0], "my": [4.0, -8.0]})
    assert [r["m"] for r in rows] == [5.0, 10.0]


def test_rounding_leaves_zero_infinity_and_flags_alone():
    assert w5.compact({"a": 0.0, "b": float("inf"), "c": True, "d": None, "e": (1.23456789, 7)}) == {
        "a": 0.0, "b": float("inf"), "c": True, "d": None, "e": [1.23457, 7]}
    assert w5.compact(object) is object


@pytest.mark.parametrize("analysis", ["statics", "dynamics"])
def test_equivalent_winch(spec, analysis):
    spec.tensioners.representation = "vertical_force"
    model = _drilling_model()
    winch = model["Tensioner1"]
    winch.name = "TopTensioner"
    winch._static["Tension"] = 3273.583
    winch._history["Tension"] = [3273.583] * 4
    doc = w5.extract(model, spec, analysis, OFX)
    value = doc["tensioners"]["TopTensioner"]
    assert (value["static"] if analysis == "statics" else value["stats"]["max"]) == 3273.58
    doc["tensioners"].clear()
    assert w5.missing_channels(doc, foundation=False)


def test_missing_hung_stress(spec):
    h = ho.hang_off_spec(spec, "hard")
    m = _hang_off_model()
    m["Riser"]._ranges["Max von Mises stress"] = (NODES, [100000, float("nan"), 90000])
    with pytest.raises(ValueError):
        w5.hang_off_summary(m, h, "dynamics", OFX)
    with pytest.raises(ValueError):
        w5.extract_hang_off(m, h, "dynamics", OFX)


def test_recoil_missing_elevation(spec):
    m = FakeModel(FakeObject(LMRP_LINE, history={"Z": {"A": [-300, -297, float("nan"), -299]}}),
                  FakeObject("Stack", history={"Z": {"B": [-300]*4}}),
                  FakeObject("TensionRing", history={"Z": [6, 9, 5, 6]}), times=T)
    with pytest.raises(ValueError):
        w5.recoil_summary(m, _recoil_spec(spec), OFX)


@pytest.mark.parametrize("analysis,key", [("statics", "vm"), ("dynamics", "vm_max")])
@pytest.mark.parametrize("damage", ["absent", "empty", "nan", "no samples", "unmapped"])
def test_stress_grid_cannot_be_replaced_by_midpoints(spec, analysis, key, damage):
    from digitalmodel.drilling_riser.postprocess.evaluate import evaluate_case

    row = {"id": "CR-07", "check_key": "von_mises", "limit": {"value": 371.85}, "unit": "MPa"}
    w = w5.extract(_drilling_model(), spec, analysis, OFX)
    graph = w["range_graphs"]["Riser"]
    graph[key] = [100000, 200000, 400000]
    cases = {None: {"channels": {"w5": w}}}
    full = evaluate_case(cases, row, {})
    assert full.status == "FAIL" and full.u == pytest.approx(400 / 371.85)
    assert not w5.missing_channels(w, foundation=False)

    if damage == "no samples":
        graph.pop("arc1_m")
    if damage == "nan":
        graph["arc_m"] = [0, float("nan"), 20]
    else:
        graph[key] = [] if damage == "no samples" else graph[key][:-1]
        if damage == "absent":
            graph.pop("arc_m")
        elif damage == "unmapped":
            graph["axis_of"].pop(key)
        else:
            graph["arc_m"] = []
    result = evaluate_case(cases, row, {})
    assert f"range_graphs.Riser.{key}" in w5.missing_channels(w, foundation=False)
    assert result.status == "NOT_EVALUATED"
