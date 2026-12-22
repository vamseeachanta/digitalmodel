"""Check the public API listed in each routed knowledge pack against live code."""

import re
from pathlib import Path

import pytest
import yaml

from scripts.docs.check_agent_pack_functions import check_pack

ROOT = Path(__file__).resolve().parents[2]
PACKAGES = (
    "subsea/trees",
    "subsea/connectors",
    "subsea/rov",
)


@pytest.fixture(scope="module")
def routes():
    registry = ROOT / "docs/registry/module-routing.yaml"
    return {
        row["module"]: row for row in yaml.safe_load(registry.read_text(encoding="utf-8"))["modules"]
    }


@pytest.mark.parametrize("package", PACKAGES)
def test_registered_functions_and_sections(routes, package):
    domain, _, leaf = package.partition("/")
    route = routes[domain]["submodules"][leaf or domain]
    assert route["agent_pack"] == f"src/digitalmodel/{package}/docs/agent-pack.md"
    pack = ROOT / route["agent_pack"]
    assert re.findall(r"^## (\d+)\.", pack.read_text(encoding="utf-8"), re.M) == [
        str(i) for i in range(1, 11)
    ]
    assert check_pack(pack, ROOT) == []
