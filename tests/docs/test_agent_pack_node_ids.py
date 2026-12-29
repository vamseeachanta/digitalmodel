# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Collect test citations in package documentation without executing tests."""

import os
import re
import subprocess
import sys
from pathlib import Path

import pytest


ROOT = Path(__file__).resolve().parents[2]
GATE_PACKS = {
    "src/digitalmodel/solvers/orcawave/docs/agent-pack.md",
    # Gates G0 and G2 cite their test nodes (#2744 item 8).
    "src/digitalmodel/synthetic_rope_mooring_fatigue/docs/agent-pack.md",
}
PACKS = sorted((ROOT / "src/digitalmodel").glob("**/docs/agent-pack.md"))


def cited_ids(pack: Path, *, include_gates: bool = False) -> list[str]:
    """Read example and, for opted-in packs, section-5 gate citations."""
    text = pack.read_text(encoding="utf-8")
    pattern = (r"(?ms)^## [45]\..*?(?=^## 6\.|\Z)" if include_gates
               else r"(?ms)^## 4\..*?(?=^## 5\.|\Z)")
    section = re.search(pattern, text)
    return list(dict.fromkeys(re.findall(
        r"`(tests/[^`\n]+::[^`\n]+)`", section[0] if section else ""
    )))


def collect_ids(ids: list[str], root: Path, basetemp: Path) -> subprocess.CompletedProcess:
    """Collect node ids in one pytest process without executing them."""
    env = {key: value for key, value in os.environ.items()
           if key not in {"GIT_DIR", "GIT_WORK_TREE", "GIT_COMMON_DIR"}}
    # An argument file holds any number of ids; a Windows command line does not.
    basetemp.parent.mkdir(parents=True, exist_ok=True)
    listing = basetemp.parent / f"{basetemp.name}-ids.txt"
    listing.write_text("\n".join(ids), encoding="utf-8", newline="\n")
    return subprocess.run(
        [sys.executable, "-m", "pytest", "--collect-only", "-q",
         "-p", "no:cacheprovider", f"--basetemp={basetemp}", f"@{listing}"],
        cwd=root, env=env, capture_output=True, text=True, check=False,
    )


def collect_pack(
    pack: Path, root: Path, basetemp: Path, *, include_gates: bool = False,
    collected: frozenset[str] = frozenset(),
) -> None:
    """Fail unless every citation of the pack collects.

    ``collected`` holds ids that an earlier run has already collected.
    """
    ids = cited_ids(pack, include_gates=include_gates)
    print(f"{pack.relative_to(root).as_posix()}: {len(ids)} ids")
    if collected.issuperset(ids):
        return
    result = collect_ids(ids, root, basetemp)
    assert result.returncode == 0, result.stdout + result.stderr


def has_gates(pack: Path) -> bool:
    return pack.relative_to(ROOT).as_posix() in GATE_PACKS


@pytest.fixture(scope="module")
def collected(tmp_path_factory) -> frozenset[str]:
    """Collect the citations of every pack in one pytest process.

    Empty when that run fails, so each pack then collects its own citations
    and the pack with the bad one is the test that fails.
    """
    ids = list(dict.fromkeys(
        node for pack in PACKS for node in cited_ids(pack, include_gates=has_gates(pack))))
    result = collect_ids(ids, ROOT, tmp_path_factory.mktemp("packs") / "collection")
    return frozenset(ids if result.returncode == 0 else ())


def test_missing_citation_fails(tmp_path: Path) -> None:
    tests = tmp_path / "tests"
    tests.mkdir()
    (tests / "test_example.py").write_text("def test_exists():\n    pass\n")
    pack = tmp_path / "agent-pack.md"
    pack.write_text("## 4. Examples\n`tests/test_example.py::test_missing`\n## 5. Limits\n")
    with pytest.raises(AssertionError, match="test_missing"):
        collect_pack(pack, tmp_path, tmp_path / "collection")


def test_missing_gate_citation_fails(tmp_path: Path) -> None:
    tests = tmp_path / "tests"
    tests.mkdir()
    (tests / "test_example.py").write_text("def test_exists():\n    pass\n")
    pack = tmp_path / "agent-pack.md"
    pack.write_text("## 4. Examples\nNone.\n## 5. Gates\n"
                    "`tests/test_example.py::test_missing`\n## 6. Pitfalls\n")
    with pytest.raises(AssertionError, match="test_missing"):
        collect_pack(pack, tmp_path, tmp_path / "collection", include_gates=True)


def test_pack_without_citations_passes(tmp_path: Path, capsys) -> None:
    pack = tmp_path / "agent-pack.md"
    pack.write_text("## 4. Examples\nNone.\n## 5. Limits\nNone.\n")
    collect_pack(pack, tmp_path, tmp_path / "collection")
    assert "agent-pack.md: 0 ids" in capsys.readouterr().out


@pytest.mark.parametrize("pack", PACKS, ids=lambda path: path.relative_to(ROOT).as_posix())
def test_agent_pack_node_ids(pack: Path, tmp_path: Path, collected: frozenset[str]) -> None:
    collect_pack(pack, ROOT, tmp_path / "collection",
                 include_gates=has_gates(pack), collected=collected)


def test_shared_collection_does_not_hide_a_missing_citation(tmp_path: Path) -> None:
    """An id that the shared run did not collect still gets a run of its own."""
    tests = tmp_path / "tests"
    tests.mkdir()
    (tests / "test_example.py").write_text("def test_exists():\n    pass\n")
    pack = tmp_path / "agent-pack.md"
    pack.write_text("## 4. Examples\n`tests/test_example.py::test_exists`\n"
                    "`tests/test_example.py::test_missing`\n## 5. Limits\n")
    with pytest.raises(AssertionError, match="test_missing"):
        collect_pack(pack, tmp_path, tmp_path / "collection",
                     collected=frozenset({"tests/test_example.py::test_exists"}))


def test_gate_collection_requires_opt_in(tmp_path: Path, capsys) -> None:
    pack = tmp_path / "agent-pack.md"
    pack.write_text("## 4. Examples\nNone.\n## 5. Gates\n"
                    "`tests/test_example.py::test_missing`\n## 6. Pitfalls\n")
    collect_pack(pack, tmp_path, tmp_path / "collection")
    assert "agent-pack.md: 0 ids" in capsys.readouterr().out


def test_power_pack_has_five_collectable_examples(tmp_path, capsys, collected):
    """Issue 2735: the documented five examples must reach collection."""
    pack = ROOT / "src/digitalmodel/power/analysis/docs/agent-pack.md"
    collect_pack(pack, ROOT, tmp_path / "collection", collected=collected)
    assert "power/analysis/docs/agent-pack.md: 5 ids" in capsys.readouterr().out


def test_power_gate_distinguishes_structural_and_solved_checks():
    text = (ROOT / "src/digitalmodel/power/analysis/docs/agent-pack.md").read_text()
    for check in ("C5", "C6"):
        assert f"| G1 | {check} |" in text
    assert "test_independently_derived_solved_network" in text
    assert "test_reference_criteria_reject_one_iteration" in text
