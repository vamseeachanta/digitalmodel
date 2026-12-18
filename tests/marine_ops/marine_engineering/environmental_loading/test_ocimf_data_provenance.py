"""Every in-repo OCIMF coefficient data file carries a provenance label.

digitalmodel#4650: the digitised curves under ``OCIMF Raw`` and the synthetic
``temp_ocimf_db.csv`` must state their provenance in the data file itself. A
reader of the file then sees the status without a sidecar. The tests also
check that the coefficient loaders still read labelled files.
"""

import importlib
import io
import re
from pathlib import Path

import numpy as np
import pytest

REPO_ROOT = Path(__file__).resolve().parents[4]
RAW_DIR = REPO_ROOT / "docs" / "domains" / "aqwa" / "scripts" / "scripts" / "OCIMF Raw"
SYNTHETIC_TABLE = (
    REPO_ROOT / "docs" / "domains" / "charts" / "phase2" / "validation" / "temp_ocimf_db.csv"
)

# No file has a verified citation. Require a status label until a real source
# and its citation requirements are established; a placeholder is not evidence.
PROVENANCE_LINE = re.compile(
    r"^#\s*(SOURCE STATUS:\s*(SYNTHETIC|UNSOURCED)\b|SYNTHETIC\b)"
)

RAW_FILES = sorted(RAW_DIR.glob("*.csv"))
LOADER_MODULES = (
    "digitalmodel.marine_ops.marine_engineering.environmental_loading.ocimf",
    "digitalmodel.marine_ops.marine_analysis.environmental_loading.ocimf",
)


def _leading_comments(path: Path) -> list[str]:
    lines = []
    for line in path.read_text(encoding="utf-8-sig").splitlines():
        if not line.startswith("#"):
            break
        lines.append(line)
    return lines


def test_raw_folder_holds_the_known_files():
    """Guard against the glob silently matching nothing after a move."""
    assert len(RAW_FILES) == 13, [p.name for p in RAW_FILES]


@pytest.mark.parametrize(
    "path", RAW_FILES + [SYNTHETIC_TABLE], ids=lambda p: p.name
)
def test_ocimf_data_file_carries_status_label(path):
    header = _leading_comments(path)
    assert any(PROVENANCE_LINE.match(line) for line in header), (
        f"{path.name} has no SYNTHETIC/UNSOURCED label "
        f"in its leading comment block"
    )


def test_synthetic_table_is_labelled_synthetic():
    assert any("SYNTHETIC" in line for line in _leading_comments(SYNTHETIC_TABLE))


@pytest.mark.parametrize(
    "line", ["# SOURCE: ?", "# SOURCE:", "# SOURCE: Example guideline, 2008"]
)
def test_source_line_cannot_replace_a_status_label(line):
    """Citation-only headers remain unsupported until a source is verified."""
    assert PROVENANCE_LINE.match(line) is None


@pytest.mark.parametrize("path", RAW_FILES, ids=lambda p: p.name)
def test_raw_curve_still_reads_as_two_numeric_columns(path):
    data = np.loadtxt(path, delimiter=",", comments="#", ndmin=2)
    assert data.shape[1] == 2
    assert len(data) >= 10
    assert np.all((data[:, 0] > -1.0) & (data[:, 0] < 181.0))


@pytest.mark.parametrize("module_name", LOADER_MODULES)
def test_database_loads_labelled_synthetic_table(module_name):
    module = importlib.import_module(module_name)
    database = module.OCIMFDatabase(str(SYNTHETIC_TABLE))
    assert len(database.data) == 117
    assert list(database.data.columns[:3]) == ["vessel_type", "displacement", "heading"]


@pytest.mark.parametrize("module_name", LOADER_MODULES)
def test_reader_skips_only_leading_comment_lines(module_name):
    """A '#' inside a data field is data, not a comment."""
    module = importlib.import_module(module_name)
    text = (
        "# SOURCE STATUS: SYNTHETIC - test vector\n"
        "#   second header line\n"
        "vessel_name,displacement,heading,CXw,CYw,CMw,CXc,CYc,CMc\n"
        "Hull #1,1,0,1,2,3,4,5,6\n"
    )
    frame = module.read_coefficient_csv(io.StringIO(text))
    assert frame["vessel_name"].tolist() == ["Hull #1"]
    assert frame["CMc"].tolist() == [6]
