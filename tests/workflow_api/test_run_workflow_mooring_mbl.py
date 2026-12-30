# ABOUTME: run_workflow envelope + golden + reserved-basename guard for mooring MBL (#3285).
"""Tests for ``run_workflow("mooring-design-mbl")`` (G3, NEW basename ``mooring_mbl``)."""

from __future__ import annotations

from pathlib import Path

import numpy as np
import pytest

from digitalmodel.engine import engine
from digitalmodel.workflow_api import ResultEnvelope, run_workflow

from tests.workflow_api.golden_helpers import deep_approx, load_golden


def test_run_workflow_mooring_mbl_citation_preserved():
    env = run_workflow("mooring-design-mbl")
    assert isinstance(env, ResultEnvelope)
    assert env.status == "ok", env.warnings
    value = env.result["value"]
    assert value["condition"] == "intact"
    assert value["safety_factor"] == pytest.approx(1.67)
    # ABS-POSITION-MOORING citation sidecar preserved on the payload ...
    citations = value["citations"]
    assert len(citations) == 1
    assert citations[0]["code_id"] == "ABS-POSITION-MOORING"
    # ... and lifted into provenance.standard_revisions
    revs = env.provenance["standard_revisions"]
    assert any(r["code_id"] == "ABS-POSITION-MOORING" for r in revs)


def test_mooring_mbl_golden():
    env = run_workflow("mooring-design-mbl", verify_reproducible=True)
    assert env.status == "ok", env.warnings
    assert env.determinism["reproducible"] is True
    golden = load_golden("mooring_mbl.json")
    # payload is fully rounded -> exact hash AND value are stable
    deep_approx(env.result, golden["result"], rel=1e-9)
    assert env.determinism["result_hash"] == golden["result_hash"]


def test_mooring_basename_still_reserved():
    # the NEW mooring_mbl arm must NOT have disturbed the reserved `mooring` arm,
    # which redirects to subsea/mooring_analysis/ via NotImplementedError.
    with pytest.raises(NotImplementedError):
        engine(cfg={"basename": "mooring"}, config_flag=False)


def _example(workflow_id):
    from digitalmodel.workflow_api.runner import build_cfg, resolve_registry_row

    return build_cfg(resolve_registry_row(workflow_id), None)


def test_inline_tension_override():
    cfg = _example("mooring-design-mbl")
    env = run_workflow("mooring-design-mbl", cfg=cfg,
                       params={"mooring_mbl_design": {"max_tension_kn": 5000}})
    assert env.status == "ok", env.warnings
    chain = env.result["value"]["results"]["R4_84mm_chain"]
    # Intact dynamic factor in the registry example, chain MBL 6978 kN.
    assert chain["utilisation_with_sf"] == round(5000 * 1.67 / 6978, 4)
    assert not chain["passes"]
    assert cfg["mooring_mbl_design"]["max_tension_kn"] == 3000


@pytest.mark.parametrize("workflow_id", ["api579-dent-screen", "unknown"])
def test_cfg_requires_matching_id(workflow_id):
    assert run_workflow(workflow_id, cfg=_example("mooring-design-mbl")).status == "error"


def test_registry_basename_cannot_be_replaced():
    env = run_workflow("mooring-design-mbl", params=_example("api579-dent-screen"),
                       verify_reproducible=True)
    assert env.status == "error" and env.determinism["result_hash"] is None


def test_output_directory_cannot_escape(tmp_path):
    path = tmp_path / "dent-report.html"
    path.write_bytes(b"saved report")
    cfg = _example("api579-dent-screen")
    cfg["default"]["config"]["overwrite"]["output"] = False
    cfg["dent_assessment"]["output_dir"] = str(tmp_path)
    env = run_workflow("api579-dent-screen", cfg=cfg)
    assert path.read_bytes() == b"saved report"
    assert env.status == "error"


@pytest.mark.parametrize(("workflow_id", "key"), [
    ("fowt-mooring", "summary_json"),
    ("fpso-spread-mooring", "summary_json"),
    ("fpso-mooring-full", "line_tensions_csv"),
])
def test_mooring_output_cannot_overwrite_saved_file(tmp_path, monkeypatch, workflow_id, key):
    if workflow_id.startswith("fpso"):
        fixtures = Path(__file__).resolve().parents[1] / "citations" / "fixtures"
        monkeypatch.setenv("LLM_WIKI_PATH", str(fixtures))
    saved = tmp_path / "saved"
    saved.write_bytes(b"original")
    cfg = _example(workflow_id)
    env = run_workflow(workflow_id, cfg=cfg, params={"output": {key: str(saved)}},
                       verify_reproducible=True)
    assert saved.read_bytes() == b"original"
    assert env.status == "error" and key in env.warnings[0]
    assert env.determinism == {"result_hash": None, "reproducible": None}


@pytest.mark.parametrize("destination", [Path("scratch/prior.json"), "{{ meta.destination }}"])
def test_mooring_inline_destination_preserves_prior_result(tmp_path, monkeypatch, destination):
    monkeypatch.chdir(tmp_path)
    # Stub the citation metadata as in the registered workflow test.
    page = tmp_path / "wikis/engineering-standards/wiki/standards/dnv-st-0359.md"
    page.parent.mkdir(parents=True)
    page.write_text("---\ncode_id: DNV-ST-0359\npublisher: DNV\nrevision: 2025-12\n---\n")
    monkeypatch.setenv("LLM_WIKI_PATH", str(tmp_path))
    saved = tmp_path / "scratch/prior.json"
    saved.parent.mkdir()
    saved.write_bytes(b"four")
    cfg = _example("fowt-mooring")
    cfg["meta"] = {"destination": str(saved)}
    params = {"output": {"summary_json": destination}}
    env = run_workflow("fowt-mooring", cfg=cfg, params=params, verify_reproducible=True)

    assert saved.read_bytes() == b"four"
    assert params["output"]["summary_json"] == destination
    if isinstance(destination, Path):
        assert env.status == "ok", env.warnings
        assert env.determinism["reproducible"] is True
        assert [item["basename"] for item in env.result["outputs"]] == ["prior.json"]
    else:
        assert env.status == "error" and "summary_json" in env.warnings[0]
        assert env.determinism == {"result_hash": None, "reproducible": None}


def test_output_templates_and_path_lists_are_normalized_before_dispatch():
    from digitalmodel.workflow_api.runner import _confine_outputs

    cfg = {"meta": {"folder": "inside"},
           "outputs": {"files": [Path("a.csv"), "{{ meta.folder }}/b.csv"]},
           "output_dir": "{{ meta.folder }}"}
    _confine_outputs(cfg, _REPO)
    assert cfg["outputs"]["files"] == ["a.csv", "inside/b.csv"]
    assert cfg["output_dir"] == str(_REPO / "inside")


@pytest.mark.parametrize("destination", ["{{ meta.next }}", "{{ meta.unknown }}"])
def test_unresolved_output_never_reaches_engine(monkeypatch, destination):
    monkeypatch.setattr("digitalmodel.engine.engine", lambda **kw: pytest.fail("dispatched"))
    cfg = _example("fowt-mooring")
    cfg["meta"] = {"next": "{{ meta.path }}", "path": "../prior.json"}
    env = run_workflow("fowt-mooring", cfg=cfg, params={"output": {"summary_json": destination}})
    assert env.status == "error" and "summary_json" in env.warnings[0]


@pytest.mark.parametrize("destination", [
    None, "", "  ", "../saved.json", r"..\saved.json", r"C:\saved.json",
    True, np.bool_(True), np.ma.masked, np.nan, np.int32(1),
    np.timedelta64(1, "s"), np.datetime64("2026-01-01"), 1 + 0j,
])
def test_mooring_output_requires_relative_filename(destination):
    cfg = _example("fowt-mooring")
    env = run_workflow("fowt-mooring", cfg=cfg,
                       params={"output": {"summary_json": destination}},
                       verify_reproducible=True)
    assert env.status == "error" and "summary_json" in env.warnings[0]
    assert env.determinism == {"result_hash": None, "reproducible": None}


@pytest.mark.parametrize("demand", [
    -5000, True, np.bool_(True), np.nan, np.inf, -np.inf, None, np.ma.masked,
    np.ma.array(5000, mask=True), np.full((3, 1), np.nan), np.timedelta64(1, "s"),
    np.datetime64("2026-01-01"), 1j, "invalid", "3000",
])
def test_invalid_tension_demand_cannot_certify_pass(demand):
    cfg = _example("mooring-design-mbl")
    cfg["mooring_mbl_design"]["max_tension_kn"] = 5000
    env = run_workflow("mooring-design-mbl", cfg=cfg, verify_reproducible=True,
                       params={"mooring_mbl_design": {"max_tension_kn": demand}})
    assert env.status == "error" and "max_tension_kn" in env.warnings[0]
    assert env.result == {}
    assert env.determinism == {"result_hash": None, "reproducible": None}
    assert cfg["mooring_mbl_design"]["max_tension_kn"] == 5000


@pytest.mark.parametrize("demand", [np.int32(5000), 0])
def test_valid_tension_demand(demand):
    env = run_workflow("mooring-design-mbl", verify_reproducible=True,
                       params={"mooring_mbl_design": {"max_tension_kn": demand}})
    assert env.status == "ok" and env.determinism["reproducible"] is True
    chain = env.result["value"]["results"]["R4_84mm_chain"]
    expected = int(demand) * 1.67 / 6978
    assert chain["utilisation_with_sf"] == round(expected, 4)
    assert chain["passes"] is (expected <= 1)


_REPO = Path(__file__).resolve().parents[2]


@pytest.mark.parametrize(("workflow_id", "block", "keys"), [
    ("tubular-design-envelope", ("tubular_design", "outputs"),
     ["envelope_csv", "summary_json", "directory"]),
    ("jacket-member-joint-checks", ("jacket_checks", "output"),
     ["members_csv", "joints_csv", "summary_json"]),
    ("wall-thickness-quickcheck", ("wall_thickness", "quickcheck"),
     ["output_json", "output_html", "output_csv"]),
    ("api579-dent-screen", ("dent_assessment",), ["output_dir"]),
])
def test_every_output_field_is_confined(tmp_path, workflow_id, block, keys):
    for key in keys:
        saved = tmp_path / f"{key}.saved"
        saved.write_bytes(b"four")
        cfg = _example(workflow_id)
        if workflow_id == "wall-thickness-quickcheck":
            cache = _REPO / "examples/workflows/wall-thickness-quickcheck/data/quickcheck_cache.json"
            cfg["wall_thickness"]["quickcheck"]["cache"] = str(cache)
        override = {key: str(saved)}
        for name in reversed(block):
            override = {name: override}
        env = run_workflow(workflow_id, cfg=cfg, params=override, verify_reproducible=True)
        assert saved.read_bytes() == b"four", key
        assert env.status == "error" and key in env.warnings[0], (key, env.warnings)
        assert env.determinism == {"result_hash": None, "reproducible": None}


@pytest.mark.parametrize("destination", ["/abs/x.csv", r"C:\x.csv", "../x.csv", " "])
def test_list_output_destination_is_confined(destination):
    from digitalmodel.workflow_api.runner import _confine_outputs

    with pytest.raises(ValueError, match="files"):
        _confine_outputs({"outputs": {"files": ["ok.csv", destination]}}, _REPO)


def test_non_path_output_settings_are_kept():
    from digitalmodel.workflow_api.runner import _confine_outputs

    cfg = {"overwrite": {"output": True},
           "outputs": {"charts": {"enabled": False}, "tables": ["csv", "json"],
                       "directory": "results/x", "note_md": "note.md"},
           "render": {"output_pattern": "case_{index}"}}
    _confine_outputs(cfg, _REPO)
    assert cfg["outputs"]["tables"] == ["csv", "json"]


def _riser_cfg():
    cfg = _example("api-rp-2rd-riser")
    inputs = cfg["code_check"]["inputs"]
    inputs["pressure_diff_MPa"] = [0.0, 0.0, 0.0]
    inputs["effective_tension_kN"] = [900.0, 1200.0, 6500.0]
    return cfg


def _riser_check(tmp_path, tension=None):
    cfg = _riser_cfg()
    if tension is not None:
        cfg["code_check"]["inputs"]["effective_tension_kN"] = tension
    out = engine(cfg=cfg, embed=True, root_folder=str(tmp_path), log_to_file=False)
    return out["code_check"]


@pytest.mark.parametrize("tension", [
    None, np.array([900, 1200, 6500], dtype=np.int32), [900, 1200, np.int32(6500)],
])
def test_riser_6500_kn_fails(tmp_path, tension):
    # sqrt((T/Ty)^2 + (M/Mp)^2) / 0.67, Ty = 448 MPa x A = 8,854.981 kN,
    # Mp = 448 MPa x (D^3 - d^3) / 6 = 700.621 kN.m, T = 6,500 kN, M = 220 kN.m.
    check = _riser_check(tmp_path, tension)
    assert check["governing_utilisation"] == pytest.approx(1.1916, abs=5e-5)
    assert check["pass"] is False
    assert run_workflow("api-rp-2rd-riser", cfg=_riser_cfg()).status == "ok"


@pytest.mark.parametrize("tension", [
    [900, 1200, False], [900, 1200, np.bool_(False)], True, False,
    [900, 1200, None], [900, 1200, np.nan], [900, 1200, np.inf],
    [900, 1200, "6500"], [900, 1200, 6500j], [900, 1200, np.timedelta64(6500, "s")],
    [900, 1200, np.datetime64("2026-01-01")], np.ma.array([900, 1200, 6500], mask=[0, 0, 1]),
    np.array([True, True, False]),
])
def test_riser_invalid_tension_cannot_pass(tension):
    env = run_workflow("api-rp-2rd-riser", cfg=_riser_cfg(), verify_reproducible=True,
                       params={"code_check": {"inputs": {"effective_tension_kN": tension}}})
    assert env.status == "error", env.result
    assert "effective_tension_kN" in env.warnings[0]
    assert env.determinism == {"result_hash": None, "reproducible": None}


@pytest.mark.parametrize("factor", [
    True, np.bool_(True), False, None, np.ma.masked, np.ma.array(1, mask=True),
    np.nan, np.inf, 0, -1, 1.01, 1 + 0j, np.timedelta64(1, "s"),
    np.datetime64("2026-01-01"), "1", "invalid", np.full((3, 1), np.nan),
])
def test_invalid_riser_design_factor_cannot_certify_pass(factor):
    cfg = _riser_cfg()
    env = run_workflow("api-rp-2rd-riser", cfg=cfg, verify_reproducible=True,
                       params={"code_check": {"inputs": {"design_factor": factor}}})
    assert env.status == "error", env.result
    assert "design_factor" in env.warnings[0]
    assert env.determinism == {"result_hash": None, "reproducible": None}
    assert cfg["code_check"]["inputs"]["design_factor"] == 0.67


@pytest.mark.parametrize("field", [
    "outer_diameter", "wall_thickness", "smys", "smts", "temperature_derating",
])
def test_riser_pipe_scalars_refuse_booleans(field):
    env = run_workflow("api-rp-2rd-riser", cfg=_riser_cfg(),
                       params={"code_check": {"inputs": {field: True}}})
    assert env.status == "error" and field in env.warnings[0]


def test_integer_riser_factor_at_upper_limit(tmp_path):
    cfg = _riser_cfg()
    cfg["code_check"]["inputs"]["design_factor"] = np.int32(1)
    check = engine(cfg=cfg, embed=True, root_folder=str(tmp_path), log_to_file=False)["code_check"]
    # Same loads as the 0.67 case. At unity the combined ratio governs directly.
    assert check["governing_utilisation"] == pytest.approx(0.7984)
    assert check["pass"] is True


@pytest.mark.parametrize("alias", ["tension_kN", "tensions_kN", "effective_tension"])
def test_riser_rejects_conflicting_tension_override(alias):
    cfg = _example("api-rp-2rd-riser")
    inputs = cfg["code_check"]["inputs"]
    inputs["pressure_diff_MPa"] = [0, 0, 0]
    inputs["bending_moment_kNm"] = [120, 180, 550]
    overrides = {"bending_moment_kNm": [120, 180, 220], alias: [900, 1200, 6500]}
    env = run_workflow("api-rp-2rd-riser", cfg=cfg, verify_reproducible=True,
                       params={"code_check": {"inputs": overrides}})
    assert env.status == "error", env.result
    assert "effective_tension_kN" in env.warnings[0] and alias in env.warnings[0]
    assert env.determinism == {"result_hash": None, "reproducible": None}
    assert inputs["effective_tension_kN"][-1] == 1500


@pytest.mark.parametrize("field", ["fab_factor", "material_factor", "condition_factor"])
@pytest.mark.parametrize("factor", [
    True, np.bool_(True), np.ma.masked, np.ma.array(1, mask=True), None, np.nan,
    np.inf, 0, -1, np.timedelta64(1, "s"), np.datetime64("2026-01-01"),
    1 + 0j, "1", "invalid", np.full((3, 1), np.nan),
])
def test_dnv_riser_rejects_invalid_factor(field, factor):
    cfg = _example("dnv-os-f201-riser")
    cfg["code_check"]["inputs"].update(
        internal_pressure_MPa=0, external_pressure_MPa=0, bending_moment_kNm=[250, 350, 480],
    )
    env = run_workflow("dnv-os-f201-riser", cfg=cfg, verify_reproducible=True,
                       params={"code_check": {"inputs": {field: factor}}})
    assert env.status == "error", env.result
    assert field in env.warnings[0]
    assert env.determinism == {"result_hash": None, "reproducible": None}


def test_dnv_riser_integer_condition_factor_preserves_failure(tmp_path):
    cfg = _example("dnv-os-f201-riser")
    cfg["code_check"]["inputs"].update(
        internal_pressure_MPa=0, external_pressure_MPa=0, bending_moment_kNm=[250, 350, 480],
        condition_factor=np.int32(1),
    )
    check = engine(cfg=cfg, embed=True, root_folder=str(tmp_path), log_to_file=False)["code_check"]
    # Registered example dimensions with 0.875 nominal wall and 0.93 yield factor.
    # 1.14 * 1.15 * ((2300 / 7298.103)**2 + (480 / 584.322)**2).
    assert check["governing_utilisation"] == pytest.approx(1.0149)
    assert check["pass"] is False


@pytest.mark.parametrize("demand", ["3800", np.ma.array(3800, mask=True), np.timedelta64(3800)])
def test_mooring_tension_alias_refuses_coercible_non_numbers(demand):
    cfg = _example("api-2sk-mooring")
    inputs = cfg["code_check"]["inputs"]
    inputs["tension_kN"] = inputs.pop("max_tension_kN")
    env = run_workflow("api-2sk-mooring", cfg=cfg, verify_reproducible=True,
                       params={"code_check": {"inputs": {"tension_kN": demand}}})
    assert env.status == "error", env.result
    assert "max_tension_kN" in env.warnings[0]
    assert env.determinism == {"result_hash": None, "reproducible": None}
