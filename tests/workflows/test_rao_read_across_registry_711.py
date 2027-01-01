"""#711: the RAO read-across registry row lists the bundled RAO files."""

from pathlib import Path

import yaml

REPO_ROOT = Path(__file__).resolve().parents[2]
EXAMPLE = REPO_ROOT / "examples/workflows/rao-read-across"


def test_bundled_rao_files_are_listed_in_the_registry():
    row = yaml.safe_load(
        (REPO_ROOT / "docs/registry/workflows/rao-read-across.yaml").read_text(
            encoding="utf-8"
        )
    )
    assert row["basename"] == "rao_analysis"
    assert row["runtime"] == "offline"
    assert all(out.startswith("examples/workflows/rao-read-across/results/") for out in row["outputs"])
    cfg = yaml.safe_load((EXAMPLE / "input.yml").read_text(encoding="utf-8"))
    for entry in cfg["Files"]:
        assert (REPO_ROOT / entry["Name"]).is_file()
