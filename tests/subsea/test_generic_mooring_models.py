"""Native YAML generation for the generic mooring case table (issue 2426).

Numbers are template values (cited by line), library values, headings or counts.
"""

import hashlib
import shutil
import subprocess
import sys
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.mooring_analysis_workflow import build_case_table, generate_models

ROOT = Path(__file__).resolve().parents[2]
BOTH = {"spread": "Mooring_L1", "turret": "Mooring_L1"}
SPREAD = "docs/domains/orcaflex/templates/mooring_systems/spread_mooring_hybrid/base/spread_mooring_base.yml"
TURRET = "docs/domains/orcaflex/templates/mooring_systems/turret_mooring_hybrid/base/turret_mooring_base.yml"
CHAIN = "docs/domains/orcaflex/library/line_types/chain_84mm_r4.yml"


def _keys(node):
    if isinstance(node, dict):
        for key, value in node.items():
            yield key
            yield from _keys(value)
    elif isinstance(node, list):
        for item in node:
            yield from _keys(item)


def test_all_cases_generate_and_validate(tmp_path):
    records = generate_models(build_case_table(ROOT, BOTH), ROOT, tmp_path)
    assert len(records) == len(list(tmp_path.glob("*.yml"))) == 32
    for record in records:
        raw = (tmp_path / record["model_file"]).read_bytes()
        assert record["yaml_valid"] is True
        assert record["model_sha256"] == hashlib.sha256(raw).hexdigest()
        assert record["native_status"] == "NOT_EVALUATED"
        assert CHAIN in record["sources"]
        assert "IncludeFile" not in set(_keys(yaml.safe_load(raw)))


def test_heading_and_damage_applied(tmp_path):
    generate_models(build_case_table(ROOT, BOTH), ROOT, tmp_path)
    model = yaml.safe_load((tmp_path / "spread-intact-135.yml").read_text())
    env = model["Environment"]  # template values 180 at spread base :45 and :52
    assert env["WaveTrains"][0]["WaveDirection"] == env["RefCurrentDirection"] == 135
    assert len(model["Lines"]) == 8
    damaged = yaml.safe_load((tmp_path / "turret-damaged-045.yml").read_text())
    names = [line["Name"] for line in damaged["Lines"]]
    assert len(names) == 7 and "Mooring_L1" not in names
    assert {line["EndBConnection"] for line in damaged["Lines"]} == {"Turret"}


def test_line_type_inlined_from_library(tmp_path):
    generate_models(build_case_table(ROOT, BOTH), ROOT, tmp_path)
    model = yaml.safe_load((tmp_path / "spread-intact-000.yml").read_text())
    (line_type,) = model["LineTypes"]
    # chain_84mm_r4.yml lines 6 and 10; Name and Category from the parent.
    assert line_type["OD"] == 0.084 and line_type["EA"] == 612000
    assert (line_type["Name"], line_type["Category"]) == ("Chain_84mm_R4", "General")


def test_unspecified_damage_not_generated(tmp_path):
    records = generate_models(build_case_table(ROOT), ROOT, tmp_path)
    assert len(list(tmp_path.glob("*.yml"))) == 16
    skipped = [r for r in records if r["model_file"] is None]
    assert len(skipped) == 16
    assert all(r["reason"] == "damaged line unspecified" for r in skipped)
    assert all(r["native_status"] == "NOT_EVALUATED" for r in skipped)


@pytest.mark.parametrize(
    "field, value",
    [
        ("basis_sha256", "0" * 64),
        ("heading_deg", np.int32(45)),
        ("heading_deg", True),
        ("heading_deg", float("nan")),
        ("heading_deg", None),
        ("system", "semi"),
    ],
)
def test_stale_or_malformed_case_rejected(tmp_path, field, value):
    cases = build_case_table(ROOT, BOTH)
    cases[3] = {**cases[3], field: value}
    with pytest.raises(ValueError):
        generate_models(cases, ROOT, tmp_path)
    assert not list(tmp_path.iterdir())


@pytest.mark.parametrize(
    "cases, root",
    [([], ROOT), ("spread", ROOT), ([None], ROOT), (None, ROOT), ("ok", True), ("ok", None), ("ok", "")],
)
def test_malformed_arguments_rejected(tmp_path, cases, root):
    if cases == "ok":
        cases = build_case_table(ROOT, BOTH)
    with pytest.raises(ValueError):
        generate_models(cases, root, tmp_path)
    with pytest.raises(ValueError):
        generate_models(build_case_table(ROOT, BOTH), ROOT, False)


@pytest.mark.parametrize(
    "old, new, match",
    [
        ("- [Chain_84mm_R4, 700, 10]", "- [Chain_Absent, 700, 10]", "line type"),
        ("EndBConnection: FPSO", "EndBConnection: Absent_Vessel", "connection"),
    ],
)
def test_reference_check_catches_what_validator_misses(tmp_path, old, new, match):
    from digitalmodel.solvers.orcaflex.calm_workflow import _load_generic
    from digitalmodel.solvers.orcaflex.yaml_utils import OrcaFlexDumper
    from digitalmodel.solvers.orcaflex.yaml_validator import OrcaFlexYAMLValidator

    root = tmp_path / "repo"
    for rel in (SPREAD, TURRET, CHAIN):
        (root / rel).parent.mkdir(parents=True, exist_ok=True)
        shutil.copy(ROOT / rel, root / rel)
    text = (root / SPREAD).read_text()
    head, tail = text.split("- Name: Mooring_L2", 1)
    (root / SPREAD).write_text(head + "- Name: Mooring_L2" + tail.replace(old, new, 1))
    cases = build_case_table(root, BOTH)  # the digest guard does not fire
    with pytest.raises(ValueError, match=match):
        generate_models(cases, root, tmp_path / "out")
    # Control: the repository validator alone accepts the mutated model.
    model = _load_generic(root / SPREAD, root, {})
    path = tmp_path / "control.yml"
    path.write_text(yaml.dump(model, Dumper=OrcaFlexDumper, sort_keys=False))
    assert OrcaFlexYAMLValidator().validate_file(path).valid


def test_regeneration_is_deterministic_and_refuses_overwrite(tmp_path):
    cases = build_case_table(ROOT, BOTH)
    first = generate_models(cases, ROOT, tmp_path)
    assert generate_models(cases, ROOT, tmp_path) == first
    (tmp_path / first[0]["model_file"]).write_text("edited: true\n")
    with pytest.raises(ValueError, match="differs"):
        generate_models(cases, ROOT, tmp_path)


def test_module_import_loads_no_solver_package():
    code = (
        "import sys, digitalmodel.mooring_analysis_workflow; "
        "assert not any(m.startswith('digitalmodel.solvers') or m == 'OrcFxAPI' "
        "for m in sys.modules)"
    )
    subprocess.run([sys.executable, "-c", code], check=True)
