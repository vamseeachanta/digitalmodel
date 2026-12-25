"""MYSTRAN stale outputs are removed without following links (issue 3040).

Every output slot is checked before any file is removed. subprocess.run is
replaced, so no solver is started. Links are synthetic, inside tmp_path.
"""

import os

import pytest

from digitalmodel.solvers.mystran import fem_chain as module
from digitalmodel.solvers.mystran.fem_chain import MystranChain

pytestmark = pytest.mark.skipif(
    not hasattr(os, "symlink") or os.name == "nt",
    reason="symbolic links need POSIX permissions",
)


@pytest.fixture
def chain(tmp_path, monkeypatch):
    calls = []

    class Done:
        returncode, stdout, stderr = 0, "", ""

    monkeypatch.setattr(module, "find_mystran", lambda: "mystran")
    monkeypatch.setattr(
        module.subprocess, "run", lambda *a, **k: calls.append(k) or Done()
    )
    work = tmp_path / "work"
    run = MystranChain(work_dir=work)
    run._bdf_path = work / "mystran_analysis.bdf"
    run.calls = calls
    return run


def test_dangling_link_in_an_output_slot_is_removed(chain, tmp_path):
    outside = tmp_path / "outside.F06"
    link = chain.work_dir / "mystran_analysis.F06"
    link.symlink_to(outside)
    chain.solve()
    assert not os.path.lexists(link)
    assert not outside.exists()
    assert len(chain.calls) == 1


def test_link_to_a_file_outside_is_removed_but_its_target_is_kept(chain, tmp_path):
    outside = tmp_path / "keep.OP2"
    outside.write_text("keep")
    link = chain.work_dir / "mystran_analysis.op2"
    link.symlink_to(outside)
    chain.solve()
    assert not os.path.lexists(link)
    assert outside.read_text() == "keep"


def test_stale_regular_files_in_both_cases_are_removed(chain):
    upper = chain.work_dir / "mystran_analysis.F06"
    lower = chain.work_dir / "mystran_analysis.err"
    upper.write_text("stale")
    lower.write_text("stale")
    chain.solve()
    assert not upper.exists() and not lower.exists()


@pytest.mark.parametrize("slot", ["mystran_analysis.ERR", "mystran_analysis.op2"])
def test_directory_in_a_slot_is_refused_before_anything_is_removed(chain, slot):
    stale = chain.work_dir / "mystran_analysis.F06"
    stale.write_text("stale")
    (chain.work_dir / slot).mkdir()
    with pytest.raises(IsADirectoryError):
        chain.solve()
    assert stale.read_text() == "stale"
    assert chain.calls == []


def test_link_to_a_directory_is_removed_not_followed(chain, tmp_path):
    target = tmp_path / "dir"
    target.mkdir()
    (target / "inside").write_text("keep")
    link = chain.work_dir / "mystran_analysis.ERR"
    link.symlink_to(target, target_is_directory=True)
    chain.solve()
    assert not os.path.lexists(link)
    assert (target / "inside").read_text() == "keep"


def test_empty_work_dir_still_launches(chain):
    chain.solve()
    assert len(chain.calls) == 1


def test_pathname_fallback_without_dir_fd_still_unlinks_links(
    chain, tmp_path, monkeypatch
):
    monkeypatch.setattr(os, "supports_dir_fd", set())
    link = chain.work_dir / "mystran_analysis.F06"
    link.symlink_to(tmp_path / "missing")
    (chain.work_dir / "mystran_analysis.ERR").mkdir()
    with pytest.raises(IsADirectoryError):
        chain.solve()
    assert os.path.lexists(link)
    (chain.work_dir / "mystran_analysis.ERR").rmdir()
    chain.solve()
    assert not os.path.lexists(link)
