"""The marine software map page is current, its evidence exists and it covers every tool of the post."""

import importlib.util
from pathlib import Path

import yaml

ROOT = Path(__file__).resolve().parents[2]
SPEC = importlib.util.spec_from_file_location("build_marine_software_map", ROOT / "scripts/docs/build_marine_software_map.py")
build = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(build)

POST_TOOLS = [
    "Ansys Mechanical", "Abaqus", "Nastran", "Femap", "Nauticus Hull", "Sesam", "NAPA Steel",
    "STAR-CCM+", "Fluent", "FINE/Marine", "OpenFOAM", "HELYX", "OrcaWave",
    "OrcaFlex", "Flexcom", "SACS", "MOSES", "AQWA", "4Subsea",
    "EPLAN", "ETAP", "PowerFactory", "SKM", "Cadmatic", "AVEVA",
]


def data():
    return yaml.safe_load((build.SECTION / "map.yaml").read_text(encoding="utf-8"))


def test_every_evidence_path_exists():
    missing = [p for p in build.evidence_paths(data()) if not (ROOT / p).exists()]
    assert missing == []


def test_every_tool_of_the_post_has_a_row():
    names = " | ".join(t["tool"] for c in data()["categories"] for t in c["tools"])
    assert [t for t in POST_TOOLS if t not in names] == []


def test_rows_have_a_known_relation_and_none_rows_carry_no_evidence_claim():
    allowed = {"reads", "writes", "reads and writes", "independent", "none"}
    for c in data()["categories"]:
        for t in c["tools"]:
            assert t["relation"] in allowed, t["tool"]
            if t["relation"] == "none":
                assert "module" not in t and "test" not in t
            else:
                assert t.get("module") and t.get("test"), t["tool"]


def test_page_is_current():
    assert build.PAGE.read_text(encoding="utf-8") == build.build()
