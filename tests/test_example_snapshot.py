import os
import stat

from tests.example_snapshot import example_snapshot


def test_new_empty_directory_changes_snapshot(tmp_path):
    (tmp_path / "input.yml").write_bytes(b"abc")
    before = example_snapshot(tmp_path)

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
