"""scripts/ci/orcfxapi_reach_audit.py: reports unmarked tests that reach OrcFxAPI through helpers."""

from __future__ import annotations

import importlib.util
import json
from pathlib import Path
import sys

ROOT = Path(__file__).resolve().parents[2]


def load(name: str):
    spec = importlib.util.spec_from_file_location(name, ROOT / f"scripts/ci/{name}.py")
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


audit = load("orcfxapi_reach_audit")


def test_licensed_calls_are_rooted_at_model_or_diffraction():
    assert audit.licensed("Model")
    assert audit.licensed("Model().CalculateStatics")
    assert audit.licensed("Diffraction().Calculate")
    assert not audit.licensed("DLLVersion")
    assert not audit.licensed("Version")
    assert not audit.licensed("ModelState.Reset")


def test_summarise_groups_by_test_and_drops_probes():
    lines = [
        json.dumps({"test": "t.py::a (call)", "call": "DLLVersion"}),
        json.dumps({"test": "t.py::a (call)", "call": "Model"}),
        json.dumps({"test": "t.py::a (setup)", "call": "Model().LoadData"}),
        json.dumps({"test": "t.py::b (call)", "call": "Version"}),
        "",
    ]
    assert audit.summarise(lines) == {"t.py::a": ["Model", "Model().LoadData"]}


def test_audit_finds_a_reach_through_a_helper_and_skips_marked_tests(tmp_path, capsys):
    """The static contract misses a reach through an imported helper; this audit does not."""
    (tmp_path / "pytest.ini").write_text("[pytest]\nmarkers =\n    solver: licensed\n")
    (tmp_path / "solve_helper.py").write_text(
        "def solve(path):\n"
        "    try:\n"
        "        import OrcFxAPI\n"
        "    except ImportError:\n"
        "        return None\n"
        "    model = OrcFxAPI.Model()\n"
        "    model.LoadData(path)\n"
        "    model.CalculateStatics()\n"
        "    return model\n"
    )
    (tmp_path / "test_sample.py").write_text(
        "import sys, pytest\n"
        "sys.path.insert(0, __file__.rsplit('/', 1)[0])\n"
        "from solve_helper import solve\n"
        "def test_unmarked():\n    solve('m.yml')\n"
        "@pytest.mark.solver\ndef test_marked():\n    solve('m.yml')\n"
        "def test_offline():\n    assert 1 + 1 == 2\n"
    )
    out = tmp_path / "result.json"
    status = audit.main([str(tmp_path / "test_sample.py"), "--json", str(out),
                         "--", "--rootdir", str(tmp_path), "-c", str(tmp_path / "pytest.ini")])
    assert status == 1
    result = json.loads(out.read_text())
    assert list(result) == ["test_sample.py::test_unmarked"]
    assert result["test_sample.py::test_unmarked"] == [
        "Model", "Model().CalculateStatics", "Model().LoadData"
    ]
