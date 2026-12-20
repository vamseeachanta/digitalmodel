"""The fast gate runs the reference test of a workflow whose sources changed (PRO-125, #5451)."""

import json
from pathlib import Path
import sys

import pytest

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts" / "ci"))

import fast_gate  # noqa: E402
import workflow_sources  # noqa: E402

ENGINE = "src/digitalmodel/engine.py"
HYDRAULICS = "src/digitalmodel/well/drilling/hydraulics.py"
CHAIN = "src/digitalmodel/marine_ops/marine_engineering/mooring_analysis/component_database.py"


def _record(tmp_path, workflows, atlases=None):
    path = tmp_path / fast_gate.WORKFLOW_SOURCES
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(json.dumps({"workflows": workflows, "atlases": atlases or {}}), encoding="utf-8")
    return tmp_path


def test_changed_source_selects_the_workflow_and_atlas_that_read_it(tmp_path):
    root = _record(tmp_path,
                   {"well-hydraulics": [ENGINE, HYDRAULICS], "fpso-mooring-full": [ENGINE, CHAIN],
                    "plate-buckling": [ENGINE]},
                   {"fpso-mooring-full": [CHAIN]})
    runs = fast_gate.recorded_runs([CHAIN], root=root)
    assert runs["nodes"] == [f"{fast_gate.WORKFLOW_TEST}[fpso-mooring-full]",
                             f"{fast_gate.ATLAS_STATUS_TEST}[fpso-mooring-full]"]
    assert runs["sampled"] is None
    assert "1 registered workflows and 1 atlases" in runs["reasons"][CHAIN]
    assert fast_gate.recorded_runs(["README.md"], root=root)["nodes"] == []
    assert fast_gate.recorded_runs([CHAIN], root=tmp_path / "no-record")["nodes"] == []


def test_above_the_limit_a_fixed_sample_runs(tmp_path):
    root = _record(tmp_path, {f"wf-{n:02d}": [ENGINE] for n in range(10)})
    first = fast_gate.recorded_runs([ENGINE], root=root, limit=4)
    assert len(first["nodes"]) == 4
    assert first["sampled"] == {"affected": 10, "run": 4}
    assert fast_gate.recorded_runs([ENGINE], root=root, limit=4)["nodes"] == first["nodes"]
    assert fast_gate.recorded_runs([ENGINE], root=root, limit=10)["sampled"] is None


def test_nodes_run_in_their_own_parallel_group_even_when_marked_slow():
    owners = {"shards": {"workflows": {"tests": ["tests/workflows/test_durable_workflows.py"],
                                       "extras": ["cad"]}}}
    nodes = [f"{fast_gate.WORKFLOW_TEST}[a]", f"{fast_gate.WORKFLOW_TEST}[b]"]
    groups = fast_gate.run_groups(["tests/x/test_plain.py", *nodes], owners, serial=[])
    (node_group,) = [group for group in groups if group.get("nodes")]
    assert node_group["tests"] == nodes
    assert node_group["extras"] == ["cad", "test"]  # the extras of the node's file
    assert fast_gate.needs(set(nodes), owners)["shards"] == ["workflows"]
    command = fast_gate.pytest_command(node_group, Path("j.xml"), "4", "", markers="not slow")
    assert command[-4:] == ["-n", "4", "--dist", "load"]
    assert "not slow" not in command  # "-m pytest" launches it; no marker filter


def test_pytest_parameter_ids_of_a_repeated_registry_id():
    assert workflow_sources.param_ids(["a", "b", "a"]) == ["a0", "b", "a1"]


def test_every_registered_workflow_and_atlas_has_a_record_entry():
    record = json.loads((ROOT / fast_gate.WORKFLOW_SOURCES).read_text(encoding="utf-8"))
    missing = workflow_sources.missing_entries(record)
    assert missing == {"workflows": [], "atlases": []}, (
        f"no entry in {fast_gate.WORKFLOW_SOURCES} for {missing}; "
        "run: python scripts/ci/workflow_sources.py generate")
    stale = sorted(set(record["workflows"]) - set(workflow_sources.expected_ids()[0]))
    assert stale == [], f"entries for workflows no longer registered: {stale}"
    # A workflow that ran has sources; one skipped offline is listed as such.
    for wid, files in record["workflows"].items():
        assert files or record["outcomes"].get(f"workflows/{wid}") == "skipped", wid
        assert all(path.startswith("src/digitalmodel/") and (ROOT / path).is_file() for path in files), wid
    for wid, files in record["atlases"].items():
        assert files, wid


@pytest.mark.parametrize("path, workflow", [
    (HYDRAULICS, "well-hydraulics"),  # #5441 changed the annulus friction it pins
    (CHAIN, "fpso-mooring-full"),  # #5446 changed chain EA
])
def test_record_maps_the_sources_of_5441_and_5446(path, workflow):
    record = json.loads((ROOT / fast_gate.WORKFLOW_SOURCES).read_text(encoding="utf-8"))
    assert path in record["workflows"][workflow]
