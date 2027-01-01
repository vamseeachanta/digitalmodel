"""Register row for the drillship marine riser and tensioner rows (#7293).

Comparator: an independent count of ``rigs`` in
``data/drilling_rigs/udw_rig_riser_systems.yml`` (nine drillships) and the
keys of that file's own ``sources`` list (S3, S4, S5).
"""
import importlib.util
import shutil
from pathlib import Path

import pytest
import yaml

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/riser_capability/build_database_register.py"
PATH = "data/drilling_rigs/udw_rig_riser_systems.yml"


@pytest.fixture(scope="module")
def builder():
    spec = importlib.util.spec_from_file_location("database_register_7293", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def test_riser_systems_file_is_a_counted_input(builder):
    data = yaml.safe_load((ROOT / PATH).read_text())
    keys = {source["key"] for source in data["sources"]}
    assert {row["source_key"] for row in data["rigs"]} <= keys
    count, provenance, status = builder.count_input(ROOT, PATH, "rigs")
    assert count == len(data["rigs"]) == 9
    assert provenance == "source_key per rig resolved in the file's sources list"
    assert status == "populated"
    assert ("Stack-ups and rig interface", PATH, "rigs", "rig riser systems") in builder.INPUTS


def test_unresolved_source_key_stops_generation(builder, tmp_path):
    target = tmp_path / PATH
    target.parent.mkdir(parents=True)
    shutil.copyfile(ROOT / PATH, target)
    data = yaml.safe_load(target.read_text())
    data["rigs"][0]["source_key"] = "S9"
    target.write_text(yaml.safe_dump(data, sort_keys=False))
    with pytest.raises(ValueError, match="S9"):
        builder.count_input(tmp_path, PATH, "rigs")


def test_fleet_file_keeps_its_file_level_provenance(builder):
    _, provenance, _ = builder.count_input(ROOT, "data/drilling_rigs/udw_rig_fleet_external.yml", "rigs")
    assert provenance == "file-level sources list"
