"""A save through a handle opened before publication must stay recoverable."""

from pathlib import Path

import pytest

from scripts.reusable._guarded_replace import guarded_replace


@pytest.mark.parametrize("when", ["after the final check", "after return"])
def test_late_save_through_open_handle_is_kept(tmp_path, monkeypatch, when):
    # The reviewer's case: capacity 77 on disk, 100 installed, and an editor
    # that opened the original flushes 84 just after the last comparison.
    path = tmp_path / "capacity.txt"
    path.write_bytes(b"77")
    handle = path.open("r+b")
    reads = []
    read_bytes = Path.read_bytes

    def save_late():
        handle.seek(0)
        handle.write(b"84")
        handle.flush()

    def read(self):
        data = read_bytes(self)
        if self.parent.name.startswith(".recovery-"):
            reads.append(self)
            if when == "after the final check" and len(reads) == 2:
                save_late()
        return data

    monkeypatch.setattr(Path, "read_bytes", read)
    try:
        kept = guarded_replace(path, b"77", b"100")
        if when == "after return":
            save_late()
    finally:
        handle.close()
    assert path.read_bytes() == b"100"
    assert [p.read_bytes() for p in tmp_path.glob(".recovery-*/capacity.txt")] == [b"84"]
    assert kept == reads[-1]


def test_new_file_keeps_nothing(tmp_path):
    path = tmp_path / "capacity.txt"
    assert guarded_replace(path, None, b"100") is None
    assert path.read_bytes() == b"100"
    assert not list(tmp_path.glob(".recovery-*"))
