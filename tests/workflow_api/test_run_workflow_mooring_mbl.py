# ABOUTME: run_workflow envelope + golden + reserved-basename guard for mooring MBL (#3285).
"""Tests for ``run_workflow("mooring-design-mbl")`` (G3, NEW basename ``mooring_mbl``)."""

from __future__ import annotations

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
