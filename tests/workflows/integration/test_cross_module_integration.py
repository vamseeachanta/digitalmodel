"""Cross-module test: go_by_folder FileScanner output feeds PatternAnalyzer.

The module used to exercise only its own mocks and asked for fixtures defined
nowhere (#4982). It now runs the real scanner over a small heading sweep and
hands its file records to the real pattern analyzer.

Hand-worked values for the tree built by ``_sweep``:

* ``heading_<hhh>.yml`` holds ``"heading_deg: <h>\\n"``: 15 bytes for 0,
  16 bytes for 30, 60 and 90, 17 bytes for 120 and 150; 15 + 3*16 + 2*17 = 97.
* ``README.md`` holds ``abc`` (3 bytes) and ``.gitkeep`` is empty (0 bytes),
  so the tree holds 8 files and 100 bytes.
* MD5 test-suite digests (RFC 1321, appendix A.5): ``""`` ->
  d41d8cd98f00b204e9800998ecf8427e and ``"abc"`` ->
  900150983cd24fb0d6963f7d28e17f72.
* PatternAnalyzer treats a filename pattern as a parameter sweep only when it
  has more than 5 files, so 6 headings form a sweep and 5 do not.
"""

from pathlib import Path

import pytest

from digitalmodel.workflows.automation.go_by_folder.analyzer import PatternAnalyzer
from digitalmodel.workflows.automation.go_by_folder.scanner import FileScanner

MD5_EMPTY = "d41d8cd98f00b204e9800998ecf8427e"
MD5_ABC = "900150983cd24fb0d6963f7d28e17f72"
SWEEP_PATTERN = "heading_{N}.yml"


def _sweep(root: Path, headings) -> Path:
    sweep = root / "sweep"
    sweep.mkdir()
    for heading in headings:
        (sweep / f"heading_{heading:03d}.yml").write_text(
            f"heading_deg: {heading}\n", encoding="ascii", newline="\n"
        )
    (root / "README.md").write_bytes(b"abc")
    (root / ".gitkeep").write_bytes(b"")
    return root


def _scan(root: Path, **kwargs):
    scanner = FileScanner(root, **kwargs)
    return scanner, list(scanner.scan())


def test_scanner_totals_sizes_and_md5(tmp_path):
    scanner, files = _scan(_sweep(tmp_path, range(0, 180, 30)))

    stats = scanner.get_statistics()
    assert stats["total_files"] == 8
    assert stats["total_size"] == 100
    assert stats["file_types"][".yml"] == {"count": 6, "total_size": 97}
    assert stats["scan_errors"] == 0

    by_name = {f["name"]: f for f in files}
    assert by_name["README.md"]["hash"] == MD5_ABC
    assert by_name[".gitkeep"]["hash"] == MD5_EMPTY
    assert by_name["heading_000.yml"]["size"] == 15  # first heading
    assert by_name["heading_150.yml"]["size"] == 17  # last heading
    assert not any(f["is_binary"] for f in files)


def test_scanner_records_feed_analyzer_sweep(tmp_path):
    _, files = _scan(_sweep(tmp_path, range(0, 180, 30)))

    result = PatternAnalyzer().detect_patterns(files)

    assert len(result["file_patterns"][SWEEP_PATTERN]) == 6
    assert result["parameter_patterns"][SWEEP_PATTERN] == {
        "type": "numeric_sequence",
        "values": [0, 30, 60, 90, 120, 150],
    }
    assert result["variation_count"] == 8
    assert "snake_case" in result["naming_conventions"]


def test_five_files_sit_on_the_sweep_threshold(tmp_path):
    """Exactly 5 files of one pattern are not a sweep (the rule is > 5)."""
    _, files = _scan(_sweep(tmp_path, range(0, 150, 30)))

    result = PatternAnalyzer().detect_patterns(files)

    assert len(result["file_patterns"][SWEEP_PATTERN]) == 5
    assert result["parameter_patterns"] == {}


@pytest.mark.parametrize(
    ("kwargs", "count", "size"),
    [
        ({"exclude_patterns": ["*.md"]}, 7, 97),
        ({"include_patterns": ["sweep/*.yml"]}, 6, 97),
    ],
)
def test_scanner_filters_reach_analyzer(tmp_path, kwargs, count, size):
    scanner, files = _scan(_sweep(tmp_path, range(0, 180, 30)), **kwargs)

    assert scanner.total_files == count
    assert scanner.total_size == size
    result = PatternAnalyzer().detect_patterns(files)
    assert result["variation_count"] == count
    assert result["parameter_patterns"][SWEEP_PATTERN]["values"][-1] == 150
