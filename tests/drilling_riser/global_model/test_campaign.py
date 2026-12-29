"""Riser campaign adapter: case -> spec, seeded statics, timing proxies, runner round trip."""

from __future__ import annotations

import json
import math
from pathlib import Path

import pytest
import yaml

from digitalmodel.drilling_riser import campaign as cp
from digitalmodel.solvers.orcaflex import orcaflex_api
from digitalmodel.solvers.orcaflex import parallel_runner as pr

from tests.solvers.orcaflex.qa_fixtures import control_fingerprint, make_qa

from .conftest import synthetic_spec
from .test_nonlinear_vessel_foundation import _vessel_motion


@pytest.fixture
def base_spec(tmp_path: Path) -> str:
    d = synthetic_spec().model_dump(mode="json")
    d["vessel_motion"] = _vessel_motion().model_dump(mode="json")
    p = tmp_path / "model-spec.yml"
    p.write_text(yaml.safe_dump({"model": d}, sort_keys=False), encoding="utf-8")
    return str(p)


def _case(base, analysis="statics", **params):
    return {"case_id": "C-1", "analysis": analysis, "params": {"base_spec": base, "statics": "direct", **params}}


def test_offset_is_along_the_heading(base_spec):
    s = cp.case_spec(_case(base_spec, heading_deg=90.0, offset_pct_wd=2.0))
    wd = s.environment.water_depth_m
    assert s.vessel_offset_m[0] == pytest.approx(0.0, abs=1e-9)
    assert s.vessel_offset_m[1] == pytest.approx(0.02 * wd)


def test_case_sets_environment_tension_and_mud(base_spec):
    c = _case(base_spec, "dynamics", heading_deg=180.0, top_tension_n=3.1e6, mud_density_kg_m3=1500.0,
              current={"depth_speed_m_s": [[0, 0.3], [75, 0.3], [76, 0.0]]},
              irregular_wave={"hs_m": 4.2, "tp_s": 9.0, "gamma": 2.0, "seed": 7},
              dynamics={"time_step_s": 0.1, "build_up_s": 10.0, "duration_s": 20.0})
    s = cp.case_spec(c)
    assert s.tensioners.total_vertical_tension_n == 3.1e6
    assert s.contents.density_kg_m3 == 1500.0
    assert s.current.direction_deg == 180.0 and s.irregular_wave.direction_deg == 180.0
    assert s.irregular_wave.seed == 7 and s.regular_wave is None
    assert s.dynamics.duration_s == 20.0


class _Obj:
    def __init__(self, typ="", **res):
        self.typeName, self._res = typ, res

    def StaticResult(self, name, *args):
        return self._res[name]


class _Model(dict):
    objects: list = []


def _fake(base_spec, *, yaw=0.0, tv_factor=1.0, balance_n=0.0):
    """A solved-model stand-in: ring yaw, tensioner vertical (factor on the target) and the ring balance."""
    from digitalmodel.drilling_riser.global_model.hand_checks import tension_references

    spec = cp.case_spec(_case(base_spec))
    t = spec.tensioners.total_vertical_tension_n * tv_factor
    w = tension_references(spec)["ring_weight_n"]
    m = _Model(TensionRing=_Obj(**{"Rotation 3": yaw, "Wetted volume": 0.0}),
               # balance = tensioner vertical - ring weight + riser end-A GZ force - inner-barrel end-B GZ force
               Riser=_Obj(**{"End GZ force": (w - t + balance_n) / 1000.0}),
               InnerBarrel=_Obj(**{"End GZ force": 0.0}))
    return m, spec, t


@pytest.mark.parametrize(("kw", "trips"), [
    ({}, None),
    ({"yaw": 180.0}, "yaw"),
    ({"yaw": math.nan}, "yaw"),
    ({"tv_factor": math.nan}, "tensioner vertical"),
    ({"balance_n": math.nan}, "balance"),
    ({"yaw": -359.6}, None),
    ({"tv_factor": 5682.0 / 6026.0}, "tensioner vertical"),
    ({"balance_n": 345e3}, "balance"),
])
def test_physical_state_checks_trip_on_the_yawed_branch(base_spec, monkeypatch, kw, trips):
    m, spec, t = _fake(base_spec, **kw)
    monkeypatch.setattr(cp, "_tensioner_vertical_n", lambda model: t)
    monkeypatch.setattr(cp, "_end_gz_n", lambda model, line, end: model[line].StaticResult("End GZ force") * 1000.0)
    if trips is None:
        info = cp.physical_state_checks(m, spec)
        assert abs(info["ring_yaw_deg"]) < 1.0
    else:
        with pytest.raises(pr.CaseFailed) as e:
            cp.physical_state_checks(m, spec)
        assert e.value.status == "nonphysical_static" and trips in str(e.value)


def test_statics_case_carries_no_wave_or_dynamics_from_the_case(base_spec):
    s = cp.case_spec(_case(base_spec))
    assert s.regular_wave is None and s.irregular_wave is None and s.current is None


solver = [pytest.mark.solver, pytest.mark.skipif(not orcaflex_api.available(), reason="OrcFxAPI not available")]


@pytest.mark.solver
@pytest.mark.skipif(not orcaflex_api.available(), reason="OrcFxAPI not available")
def test_seeded_statics_matches_direct_statics_on_the_fixed_base_model(base_spec, tmp_path):
    from digitalmodel.drilling_riser.global_model import orcaflex_run as orun
    from digitalmodel.drilling_riser.global_model.build import write_model

    spec = cp.case_spec(_case(base_spec, heading_deg=0.0, offset_pct_wd=1.0))
    m1 = orun.load_and_solve_statics(write_model(spec, tmp_path / "a") / "master.yml")
    m2 = orun.load_model(write_model(spec, tmp_path / "b") / "master.yml")
    info = cp.seeded_statics(m2, spec)
    assert info["steps"] == 7  # -2 % -> +1 % WD in 0.5 % steps
    # the global-force ring balance closes at an offset (the effective-tension form does not)
    chk = cp.physical_state_checks(m2, spec)
    assert abs(chk["ring_balance_n"]) < 1e-4 * spec.tensioners.total_vertical_tension_n
    assert orun.end_effective_tensions(m2)["riser_top_n"] == pytest.approx(
        orun.end_effective_tensions(m1)["riser_top_n"], rel=1e-5)
    assert m2["Vessel"].InitialX == pytest.approx(0.01 * spec.environment.water_depth_m)


@pytest.mark.solver
@pytest.mark.skipif(not orcaflex_api.available(), reason="OrcFxAPI not available")
def test_statics_settings_change_the_path_not_the_static_state(base_spec, tmp_path):
    from digitalmodel.drilling_riser.global_model import orcaflex_run as orun
    from digitalmodel.drilling_riser.global_model.build import write_model

    plain = _case(base_spec, heading_deg=0.0, offset_pct_wd=1.0, statics="seeded")
    tuned = _case(base_spec, heading_deg=0.0, offset_pct_wd=1.0, statics="seeded", statics_max_iterations=1000,
                  statics_damping=[5, 50], statics_step_pct=0.25)
    ad = cp.RiserCampaignAdapter()
    te = []
    for i, c in enumerate((plain, tuned)):
        m = orun.load_model(ad.build(c, tmp_path / str(i)))
        info = ad.statics(m, c)
        te.append(orun.end_effective_tensions(m)["riser_bottom_n"])
    assert info["statics_max_iterations"] == 1000 and info["statics_damping"] == [5.0, 50.0]
    # still water: aiding current -2 % -> +1 % WD in 0.25 % steps (13 solves), then the current removed (1 solve)
    assert info["steps"] == 14 and info["strategy"] == "aid_current"
    assert te[1] == pytest.approx(te[0], rel=1e-5)


@pytest.mark.solver
@pytest.mark.skipif(not orcaflex_api.available(), reason="OrcFxAPI not available")
def test_runner_with_campaign_adapter_statics_modal_regular_and_proxies(base_spec, tmp_path):
    dyn = {"time_step_s": 0.1, "build_up_s": 9.0, "duration_s": 18.0}
    cases = [
        {"case_id": "ST", "analysis": "statics", "params": {"base_spec": base_spec, "modal_modes": 2}},
        {"case_id": "RG", "analysis": "dynamics", "params": {
            "base_spec": base_spec, "heading_deg": 180.0, "regular_wave": {"height_m": 3.0, "period_s": 9.0},
            "dynamics": dyn}},
        {"case_id": "IR", "analysis": "dynamics", "params": {
            "base_spec": base_spec, "heading_deg": 180.0, "dynamics": dyn,
            "irregular_wave": {"hs_m": 2.0, "tp_s": 9.0, "gamma": 2.0, "seed": 3}}},
        {"case_id": "DO", "analysis": "dynamics", "params": {
            "base_spec": base_spec, "heading_deg": 0.0, "dynamics": dyn,
            "proxy": {"kind": "drift_off", "speed_change_m_s": 0.5}}},
        {"case_id": "RC", "analysis": "dynamics", "params": {
            "base_spec": base_spec, "heading_deg": 0.0, "dynamics": {**dyn, "time_step_s": 0.02},
            "proxy": {"kind": "disconnect"}}},
    ]
    # Synthetic controls exercise admission mechanics, not engineering qualification.
    from digitalmodel.drilling_riser.campaign import ADAPTER

    controls = tmp_path / "controls"
    fingerprints = {
        case["case_id"]: control_fingerprint(
            ADAPTER.build(case, controls / case["case_id"] / "model"), case)
        for case in cases
    }
    qa = make_qa(cases, controls / "qa", fingerprints, version="11.6c")
    out = pr.run_cases(cases, adapter="digitalmodel.drilling_riser.campaign:ADAPTER", out_dir=tmp_path,
                       max_workers=5, qa=qa)
    by = {r["case_id"]: r for r in out["results"]}
    assert {k: r["status"] for k, r in by.items()} == {k: "ok" for k in by}, [r.get("message") for r in by.values()]
    ch = {k: json.loads((tmp_path / r["results_path"]).read_text(encoding="utf-8"))["channels"] for k, r in by.items()}
    assert len(ch["ST"]["modes"]) == 2
    assert ch["RG"]["te_top_max_n"] > ch["RG"]["te_top_min_n"]
    # drift-off proxy: uniform acceleration to 0.5 m/s over 18 s -> 4.5 m travelled along +x
    assert ch["DO"]["series"]["vessel_x_m"]["max"] == pytest.approx(4.5, abs=0.3)
    # disconnect proxy: the released riser rises
    assert ch["RC"]["series"]["ring_z_m"]["max"] > ch["RC"]["series"]["ring_z_m"]["min"]
    assert all(math.isfinite(r["timings_s"]["total"]) for r in by.values())


def test_stack_segment_refinement_caps_every_stack_segment(base_spec):
    """W405 (owner, 2026-09-28): the stack connectors sit on nodes, where the effective tension jumps by half of each
    adjacent segment's weight; from batch 2 the stack segments are at most 0.1 m. Only the stack is refined."""
    base = cp.case_spec(_case(base_spec))
    ref = cp.case_spec(_case(base_spec, stack_segment_m=0.1))
    assert all(s.segment_length_m == pytest.approx(min(0.1, b.segment_length_m)) for s, b in zip(ref.stack, base.stack))
    assert [s.segment_length_m for s in ref.riser] == [s.segment_length_m for s in base.riser]
    assert [s.segment_length_m for s in ref.inner_barrel] == [s.segment_length_m for s in base.inner_barrel]
    with pytest.raises(ValueError, match="stack_segment_m"):
        cp.case_spec(_case(base_spec, stack_segment_m=0.0))


def test_coupling_segments_split_every_joint_end_into_short_pieces():
    """E04 (owner, 2026-10-08): OrcaFlex reports ZZ stress at mid-segments, so the CR-10 coupling stations are read
    half a segment away from each coupling (0.25-2.5 m). With ``coupling_segment_m`` every riser joint end gets a
    segment of that length, so the station lies coupling_segment_m / 2 from the coupling on each side."""
    from digitalmodel.drilling_riser.postprocess.stress_range import JOINT_LENGTH_M as J
    from digitalmodel.drilling_riser.postprocess.stress_range import coupling_positions, joint_sections

    secs = [{"name": "Outer barrel", "length_m": 18.288, "segment_length_m": 1.0},
            {"name": "Pup", "length_m": 3.048, "segment_length_m": 1.0},
            {"name": "Slick", "length_m": 2 * J, "segment_length_m": 4.0},
            {"name": "LFJ upper body", "length_m": 0.15, "segment_length_m": 0.4}]
    out = cp.split_at_couplings(secs, 0.1)
    got = [(s["name"], round(s["length_m"], 6), s["segment_length_m"]) for s in out]
    assert got == [("Outer barrel #1", 0.1, 0.1), ("Outer barrel #2", 18.088, 1.0), ("Outer barrel #3", 0.1, 0.1),
                   ("Pup #1", 0.1, 0.1), ("Pup #2", 2.848, 1.0), ("Pup #3", 0.1, 0.1),
                   ("Slick #1", 0.1, 0.1), ("Slick #2", round(J - 0.2, 6), 4.0), ("Slick #3", 0.1, 0.1),
                   ("Slick #4", 0.1, 0.1), ("Slick #5", round(J - 0.2, 6), 4.0), ("Slick #6", 0.1, 0.1),
                   ("LFJ upper body", 0.15, 0.1)]  # too short to split: segments capped
    lengths, names = joint_sections([{"line_type": s["name"], "length_m": s["length_m"]} for s in out])
    assert names == ["Outer barrel", "Pup", "Slick", "LFJ upper body"]
    assert lengths == pytest.approx([18.288, 3.048, 2 * J, 0.15])
    assert coupling_positions(lengths) == pytest.approx(coupling_positions([s["length_m"] for s in secs]))
    with pytest.raises(ValueError, match="coupling_segment_m"):
        cp.split_at_couplings(secs, 0.0)


def test_coupling_segment_m_refines_only_the_riser_and_keeps_its_length(base_spec):
    base = cp.case_spec(_case(base_spec))
    ref = cp.case_spec(_case(base_spec, coupling_segment_m=0.1))
    assert sum(s.length_m for s in ref.riser) == pytest.approx(sum(s.length_m for s in base.riser))
    assert len(ref.riser) > len(base.riser)
    assert [s.name for s in ref.stack] == [s.name for s in base.stack]
    assert [s.name for s in ref.inner_barrel] == [s.name for s in base.inner_barrel]
    # every piece keeps its parent's properties (only length and segment length change)
    parent = {s.name: s for s in base.riser}
    for s in ref.riser:
        p = parent[s.name.split(" #")[0]]
        assert (s.ei_nm2, s.ea_n, s.stress_od_m, s.mass_per_m_kg) == (p.ei_nm2, p.ea_n, p.stress_od_m, p.mass_per_m_kg)


class _FakeObj:
    def __init__(self, type_name: str, stages=()):
        self.typeName = type_name
        self.stages = list(stages)
        self.set_calls: list[tuple] = []

    def GetDataRowCount(self, name):  # noqa: N802 - OrcFxAPI spelling
        return len(self.stages)

    def GetData(self, name, row):  # noqa: N802
        return self.stages[row]

    def SetData(self, name, row, value):  # noqa: N802
        self.set_calls.append((name, row, value))
        if name == "StageValue":
            self.stages[row] = value


class _FakeModel:
    def __init__(self):
        self.riser = _FakeObj("Line")
        self.winches = [_FakeObj("Winch", [1.0e6, 2.0e6]), _FakeObj("Winch", [3.0e6])]
        self.objects = [self.riser, *self.winches]

    def __getitem__(self, name):
        assert name == "Riser"
        return self.riser


def _disconnect(monkeypatch, proxy):
    from digitalmodel.drilling_riser.global_model import hand_checks

    monkeypatch.setattr(hand_checks, "tension_references",
                        lambda spec: {"riser_top_n": 4.0e6, "riser_bottom_n": 1.0e6, "ring_weight_n": 1.0e6})
    ad = cp.RiserCampaignAdapter()
    case = {"case_id": "RC", "analysis": "dynamics", "params": {"proxy": proxy}}
    ad._specs["RC"] = object()  # the fake references above do not read the spec
    m = _FakeModel()
    ad.prepare(m, case)
    return m


def test_disconnect_tension_factor_zero_is_honoured_not_defaulted(monkeypatch):
    m = _disconnect(monkeypatch, {"kind": "disconnect", "tension_factor": 0.0})
    assert [w.stages[-1] for w in m.winches] == [0.0, 0.0]
    assert m.winches[0].stages[0] == 1.0e6  # only the last stage is scaled
    assert ("ConnectionReleaseStage", 1, 1) in m.riser.set_calls


def test_disconnect_tension_factor_default_when_absent(monkeypatch):
    m = _disconnect(monkeypatch, {"kind": "disconnect"})
    f = 1.02 * (4.0e6 - 1.0e6 + 1.0e6) / (4.0e6 + 1.0e6)
    assert m.winches[0].stages[-1] == pytest.approx(2.0e6 * f)
    assert m.winches[1].stages[-1] == pytest.approx(3.0e6 * f)


def test_nan_hang_off_yaw(base_spec):
    model, _, _ = _fake(base_spec, yaw=math.nan)
    spec = cp.case_spec(_case(base_spec, hang_off={"mode": "hard"}))
    with pytest.raises(pr.CaseFailed, match="yaw"):
        cp.physical_state_checks(model, spec)


def test_coupling_keeps_edp_top(tmp_path):
    from .test_open_water import _ow_case

    spec = cp.case_spec(_ow_case(tmp_path, coupling_segment_m=.1))
    assert spec.stress_joint_base_arc_m == pytest.approx(6 + 280 + 4 * 1.5)
    assert spec.riser[-1].name == "EDP"


def test_running_before_refinement(base_spec):
    running = {"deployed_pct_wd": 25, "payload": "LMRP only"}
    spec = cp.case_spec(_case(base_spec, running=running, coupling_segment_m=.1))
    assert sum(s.length_m for s in spec.riser) == pytest.approx(18 + .25 * (80 + 150 + 50) + 1.5)
    assert any(cp.SPLIT_MARK in s.name for s in spec.riser)


def test_open_water_invalid_step(tmp_path):
    from .test_open_water import _ow_case

    spec = cp.case_spec(_ow_case(tmp_path))
    with pytest.raises(ValueError, match="statics_step_pct"):
        cp.open_water_statics(None, spec, {"statics": "seeded", "statics_step_pct": -.5})


@pytest.mark.parametrize("design", ["running", "open_water"])
def test_refined_riser_in_orcaflex_files(base_spec, tmp_path, design):
    """Read the section table passed to OrcaFlex after trimming and refinement."""
    from .test_open_water import _ow_case

    if design == "running":
        running = {"deployed_pct_wd": 25, "payload": "LMRP only"}
        case = _case(base_spec, running=running, coupling_segment_m=.1)
    else:
        case = _ow_case(tmp_path, coupling_segment_m=.1)
    master = cp.RiserCampaignAdapter().build(case, tmp_path / design)
    objects = yaml.safe_load((master.parent / "includes/20_generic_objects.yml").read_text(encoding="utf-8"))
    riser = next(line for line in objects["Lines"] if line["Name"] == "Riser")
    sections = riser["LineType, Length, TargetSegmentLength"]
    assert sections[0][1:] == [.1, .1]
    if design == "running":
        # Outer barrel, one quarter of the joints, lower flex joint body.
        assert math.fsum(row[1] for row in sections) == pytest.approx(18 + .25 * (80 + 150 + 50) + 1.5)
    else:
        # A single 3 m EDP starts immediately below the four stress-joint sections.
        assert sections[-1][:2] == ["EDP", 3.0]
        assert math.fsum(row[1] for row in sections[:-1]) == pytest.approx(6 + 280 + 4 * 1.5)


def test_recoil_and_cross_current_in_orcaflex_files(base_spec, tmp_path):
    """Check the inputs used by the calibration and heading tests against the generated model."""
    case = _case(
        base_spec, "dynamics", heading_deg=0, offset_pct_wd=5,
        current={"depth_speed_m_s": [[0, .6], [300, .1]]}, current_direction_deg=90,
        dynamics={"time_step_s": .05, "build_up_s": 10, "duration_s": 20},
        recoil={"closure_s": 2.5, "step_s": .5},
    )
    master = cp.RiserCampaignAdapter().build(case, tmp_path / "recoil")
    includes = master.parent / "includes"
    objects = yaml.safe_load((includes / "20_generic_objects.yml").read_text(encoding="utf-8"))
    env = yaml.safe_load((includes / "03_environment.yml").read_text(encoding="utf-8"))["Environment"]
    general = yaml.safe_load((includes / "01_general.yml").read_text(encoding="utf-8"))["General"]
    assert objects["Vessels"][0]["InitialPosition"][:2] == pytest.approx([.05 * 309.5, 0])
    assert (env["RefCurrentSpeed"], env["RefCurrentDirection"]) == (.6, 90)
    assert general["StageDuration"] == [10, .5, .5, .5, .5, .5, 17.5]
    # Each line supports 500 kN vertically over a 13.8 m rise and a 1.95 m radial offset.
    static_kn = 500 * math.hypot(13.8, 1.95) / 13.8
    assert len(objects["Winches"]) == 6
    for winch in objects["Winches"]:
        rows = winch["StageMode, StageValue"]
        assert len(rows) == 1 + len(general["StageDuration"])
        assert all(mode == "Specified tension" for mode, _ in rows)
        assert [rows[0][1], rows[1][1]] == pytest.approx([static_kn, static_kn])
        assert rows[-1][1] == pytest.approx(382.196, abs=.0005)
