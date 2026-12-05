import os
import stat
import logging
from pathlib import Path

import pytest

from tests.example_snapshot import example_snapshot


def test_new_empty_directory_changes_snapshot(tmp_path):
    (tmp_path / "input.yml").write_bytes(b"abc")
    before = example_snapshot(tmp_path)
    metadata = (tmp_path / "input.yml").stat()
    assert before[Path("input.yml")] == (stat.S_IFREG, len(b"abc"), metadata.st_mtime_ns)

    empty = tmp_path / "empty"
    empty.mkdir()
    after = example_snapshot(tmp_path)

    assert after != before
    directory_type, _, mtime_ns = after[empty.relative_to(tmp_path)]
    assert directory_type == stat.S_IFDIR
    assert mtime_ns == empty.stat().st_mtime_ns


def test_same_size_rewrite_changes_snapshot(tmp_path):
    path = tmp_path / "input.yml"
    path.write_bytes(b"abc")
    before = example_snapshot(tmp_path)
    original = path.stat()

    path.write_bytes(b"xyz")
    # Set a distinct mtime even on filesystems with coarse timestamp resolution.
    os.utime(path, ns=(original.st_atime_ns, original.st_mtime_ns + 2_000_000_000))

    assert example_snapshot(tmp_path) != before


def test_unchanged_folder_has_equal_snapshots(tmp_path):
    nested = tmp_path / "nested"
    nested.mkdir()
    (nested / "input.yml").write_bytes(b"abc")
    before = example_snapshot(tmp_path)

    assert example_snapshot(tmp_path) == before


@pytest.mark.parametrize("layout", ["inside", "outside"])
@pytest.mark.parametrize("absolute", [False, True])
def test_case_output_path_layout(tmp_path, layout, absolute):
    from tests.example_snapshot import case_output_path

    checkout = tmp_path / "checkout"
    case = (checkout if layout == "inside" else tmp_path) / "case"
    case.mkdir(parents=True)
    output = case / "result.csv"
    output.write_bytes(b"value\n1\n")
    reported = output if absolute or layout == "outside" else output.relative_to(checkout)
    assert case_output_path(reported, checkout, case) == output


@pytest.mark.parametrize("escape", ["absolute", "parent", "symlink"])
def test_case_output_path_rejects_escape(tmp_path, escape):
    from tests.example_snapshot import case_output_path

    case = tmp_path / "case"
    case.mkdir()
    outside = tmp_path / "other.csv"
    outside.write_bytes(b"value\n1\n")
    reported = {"absolute": outside, "parent": Path("../other.csv")}.get(escape)
    if escape == "symlink":
        reported = case / "link.csv"
        reported.symlink_to(outside)
    with pytest.raises(AssertionError, match="outside the case directory"):
        case_output_path(reported, case, case)


def test_snapshot_mismatch_lists_entry_changes():
    from tests.example_snapshot import assert_snapshot_unchanged

    before = {Path("removed"): (1, 2, 3), Path("changed"): (1, 2, 3)}
    after = {Path("added"): (1, 2, 3), Path("changed"): (1, 2, 4)}
    with pytest.raises(AssertionError, match="added: added; removed: removed; changed: changed"):
        assert_snapshot_unchanged(before, after)
    assert_snapshot_unchanged(before, before)


def test_root_handlers_restored_and_created_handler_closed(tmp_path):
    from tests.example_snapshot import preserved_root_handlers

    original = list(logging.root.handlers)
    with pytest.raises(RuntimeError, match="engine failure"):
        with preserved_root_handlers():
            created = logging.FileHandler(tmp_path / "engine.log")
            logging.root.handlers = [created]
            raise RuntimeError("engine failure")
    assert logging.root.handlers == original
    assert created.stream is None
