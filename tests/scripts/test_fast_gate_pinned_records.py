"""The PR gate runs the checks of committed records that pin a changed path (PRO-154).

On 20 Dec 2026 the domain checks failed on main for the implementation-map families,
the production agent pack and the riser input register: #5400 and #5446 moved lines and
rows those records pin, and the fast gate selected none of their tests.
"""

import json
from pathlib import Path
import sys

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts" / "ci"))

import fast_gate  # noqa: E402


def test_the_changes_that_broke_main_select_their_checks():
    # #5400 moved lines of vlp_correlations.py; #5446 removed a row of sn_curves.yaml;
    # the geotechnics family pins piles.py.
    found = fast_gate.pinned_nodes([
        "src/digitalmodel/production_engineering/vlp_correlations.py",
        "data/fatigue/sn_curves.yaml",
        "src/digitalmodel/geotechnical/piles.py",
    ])
    assert set(found["nodes"]) == {
        fast_gate.PACK_NODE.format("production_engineering"),
        *fast_gate.REGISTER_NODES,
        fast_gate.FAMILY_NODE.format("geotechnics"),
    }
    assert set(found["reasons"]) == {
        "src/digitalmodel/production_engineering/vlp_correlations.py",
        "data/fatigue/sn_curves.yaml",
        "src/digitalmodel/geotechnical/piles.py",
    }


def test_an_unpinned_change_selects_nothing():
    assert fast_gate.pinned_nodes(["README.md", "src/digitalmodel/__init__.py"]) == {"nodes": [], "reasons": {}}


def test_every_family_node_names_a_parameter_of_the_test(tmp_path):
    members = fast_gate._literal_assignment(ROOT / fast_gate.FAMILY_TEST, "MEMBERS")
    assert members, "the families test must keep MEMBERS as a literal for the gate to read"
    root = tmp_path
    (root / "tests/docs").mkdir(parents=True)
    (root / fast_gate.FAMILY_TEST).write_text('MEMBERS = {"scour": (("geotechnical/scour.py", "f"),)}\n')
    (root / "docs/registry").mkdir(parents=True)
    (root / fast_gate.IMPLEMENTATION_MAP).write_text(json.dumps({"families": [
        {"id": "scour", "implementations": [{"path": "src/digitalmodel/geotechnical/scour.py"}]},
        {"id": "unlisted", "implementations": [{"path": "src/digitalmodel/geotechnical/scour.py"}]},
    ]}))
    found = fast_gate.pinned_nodes(["src/digitalmodel/geotechnical/scour.py"], root)
    assert found["nodes"] == [fast_gate.FAMILY_NODE.format("scour")]
    # A second selection in the same process must see either input change.
    (root / fast_gate.FAMILY_TEST).write_text('MEMBERS = {"unlisted": ()}\n')
    changed = fast_gate.pinned_nodes(["src/digitalmodel/geotechnical/scour.py"], root)
    assert changed["nodes"] == [fast_gate.FAMILY_NODE.format("unlisted")]
    (root / fast_gate.IMPLEMENTATION_MAP).write_text('{"families": []}')
    assert fast_gate.pinned_nodes(["src/digitalmodel/geotechnical/scour.py"], root)["nodes"] == []


def test_the_pinned_nodes_fit_in_the_gate():
    durations = json.loads((ROOT / "scripts/ci/test_durations.json").read_text(encoding="utf-8"))
    # Whole files: the selected nodes are a part of each. The register and pack files are
    # small enough to run whole; the families file is not, so only single nodes are chosen.
    assert durations.get(fast_gate.PACK_TEST, 0) < 30
    assert durations.get("tests/riser_capability/test_database_register.py", 0) < 60
    assert all("[" in node for node in [fast_gate.FAMILY_NODE.format("x")])
