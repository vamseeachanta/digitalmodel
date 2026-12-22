"""Writers of OrcaFlex and OrcaWave input pass a no-alias dumper (assetutilities#250).

Oracle: PyYAML writes an object referenced twice with an anchor and an alias
(``&id001`` / ``*id001``) unless the dumper's ``ignore_aliases`` returns True;
the OrcaFlex and OrcaWave YAML readers reject both. Each call site below writes
text that OrcaFlex or OrcaWave reads, so each must pass a dumper from
``digitalmodel.common.yaml_dump``. The guard reads the call sites from source,
so it holds even where no test data happens to share an object today.
"""

from __future__ import annotations

import ast
from pathlib import Path

import pytest
import yaml

from digitalmodel.common.yaml_dump import NoAliasDumper, NoAliasSafeDumper

SRC = Path(__file__).resolve().parents[3] / "src" / "digitalmodel"

# (module path, function that writes OrcaFlex or OrcaWave input)
WRITERS = [
    ("data_systems/data_procurement/mooring/database_clients/chain_db_client.py",
     "to_orcaflex_line_type"),
    ("data_systems/data_procurement/mooring/database_clients/synthetic_rope_db_client.py",
     "to_orcaflex_line_type"),
    ("data_systems/data_procurement/mooring/database_clients/wire_rope_db_client.py",
     "to_orcaflex_line_type"),
    ("data_systems/data_procurement/riser/database_clients/pipe_db_client.py",
     "to_orcaflex_line_type"),
    ("data_systems/data_procurement/mooring/client.py", "to_orcaflex_mooring"),
    ("workflows/mcp_server/orcawave/core/mcp_server.py", "export_to_orcaflex"),
    ("subsea/catenary_riser/legacy/orcaflexModel.py", "WriteOrcaflexModel"),
    ("solvers/orcawave/diffraction/orchestrator.py", "_create_vessel_config"),
]

NO_ALIAS = {NoAliasDumper.__name__, NoAliasSafeDumper.__name__}


def _yaml_dump_calls(path: Path, function: str) -> list[ast.Call]:
    tree = ast.parse(path.read_text(encoding="utf-8"))
    bodies = [
        node for node in ast.walk(tree)
        if isinstance(node, (ast.FunctionDef, ast.AsyncFunctionDef)) and node.name == function
    ]
    assert bodies, f"{function} not found in {path}"
    return [
        node for body in bodies for node in ast.walk(body)
        if isinstance(node, ast.Call)
        and isinstance(node.func, ast.Attribute)
        and isinstance(node.func.value, ast.Name)
        and node.func.value.id == "yaml"
        and node.func.attr in {"dump", "safe_dump", "dump_all", "safe_dump_all"}
    ]


@pytest.mark.parametrize(("module", "function"), WRITERS)
def test_writer_passes_a_no_alias_dumper(module, function):
    calls = _yaml_dump_calls(SRC / module, function)
    assert calls, f"no yaml dump call in {module}:{function}"
    for call in calls:
        dumper = next((k.value for k in call.keywords if k.arg == "Dumper"), None)
        assert isinstance(dumper, ast.Name) and dumper.id in NO_ALIAS, (
            f"{module}:{call.lineno} writes OrcaFlex/OrcaWave input without a no-alias dumper"
        )


def test_control_plain_dumper_aliases_a_shared_object():
    shared = [1.0, 2.0]
    text = yaml.dump({"a": shared, "b": shared})
    assert "&id001" in text and "*id001" in text


def test_legacy_model_writer_repeats_a_shared_object_in_full(tmp_path):
    from digitalmodel.subsea.catenary_riser.legacy.orcaflexModel import WriteOrcaflexModel

    shared = {"OD": 0.3, "ID": 0.25}
    out = tmp_path / "model.yml"
    WriteOrcaflexModel([{"LineTypeA": shared, "LineTypeB": shared}],
                       {"Analysis": {"fe_filename": str(out)}})
    text = out.read_text(encoding="utf-8")

    assert "&id" not in text and "*id" not in text
    data = yaml.safe_load(text)
    assert data["LineTypeA"] == data["LineTypeB"] == shared
