"""Working directory versus package checkout warning for ``refresh`` (#1350).

``REPO_ROOT`` is anchored to the imported module, so a shell in one checkout
can drive another checkout's atlases. ``refresh`` reports that on standard
error only; standard output and exit codes do not change. All directories are
synthetic temporary paths; no atlas is built.
"""

from pathlib import Path

import pytest

from digitalmodel.parametric import refresh
from digitalmodel.parametric.refresh import checkout_mismatch


@pytest.fixture
def dirs(tmp_path):
    checkout = tmp_path / "checkout"
    for path in (checkout / "src", checkout / "atlases", tmp_path / "elsewhere",
                 tmp_path / "checkout-other"):
        path.mkdir(parents=True)
    return {
        "checkout": checkout.resolve(),
        "src": (checkout / "src").resolve(),
        "elsewhere": (tmp_path / "elsewhere").resolve(),
        "parent": tmp_path.resolve(),
        "other": (tmp_path / "checkout-other").resolve(),
    }


@pytest.mark.parametrize("where", ["checkout", "src"])
def test_inside_the_checkout_is_not_a_mismatch(dirs, where):
    assert checkout_mismatch(dirs[where], dirs["checkout"]) is None


@pytest.mark.parametrize("where", ["elsewhere", "parent", "other"])
def test_outside_the_checkout_names_both_locations(dirs, where):
    message = checkout_mismatch(dirs[where], dirs["checkout"])
    assert message is not None
    assert message.startswith(f"package checkout is {dirs['checkout']} ")
    assert f"working directory is {dirs[where]};" in message


def test_sibling_with_shared_prefix_is_a_mismatch(dirs):
    assert str(dirs["other"]).startswith(str(dirs["checkout"]))
    assert checkout_mismatch(dirs["other"], dirs["checkout"]) is not None


def test_unnormalised_working_directory_inside_the_checkout_is_resolved(dirs):
    # Lexically outside the checkout, physically inside it.
    cwd = dirs["elsewhere"] / ".." / "checkout" / "src"
    assert not cwd.is_relative_to(dirs["checkout"])
    assert checkout_mismatch(cwd, dirs["checkout"]) is None


def test_unnormalised_checkout_path_is_resolved(dirs):
    root = dirs["elsewhere"] / ".." / "checkout"
    assert not dirs["src"].is_relative_to(root)
    assert checkout_mismatch(dirs["src"], root) is None


def test_symlinked_working_directory_resolves_to_its_target(dirs):
    link = dirs["parent"] / "link-to-checkout"
    link.symlink_to(dirs["checkout"], target_is_directory=True)
    assert checkout_mismatch(link / "src", dirs["checkout"]) is None
    assert checkout_mismatch(dirs["elsewhere"], link) is not None


def test_unavailable_working_directory_names_the_checkout(dirs):
    message = checkout_mismatch(None, dirs["checkout"])
    assert message is not None
    assert "working directory is unavailable" in message
    assert str(dirs["checkout"]) in message


@pytest.fixture
def patched(monkeypatch, dirs):
    monkeypatch.setattr(refresh, "REPO_ROOT", dirs["checkout"])
    monkeypatch.setattr(refresh, "DEFAULT_ATLAS_ROOT", dirs["checkout"] / "atlases")
    monkeypatch.setattr(refresh, "parametric_workflow_ids", lambda: [])
    monkeypatch.setattr(refresh, "LIBRARY_EXPECTATIONS", {})
    return dirs


def _run(monkeypatch, capsys, where, argv):
    monkeypatch.chdir(where)
    code = refresh.main(argv)
    captured = capsys.readouterr()
    return code, captured.out, captured.err


@pytest.mark.parametrize("argv", [[], ["--apply"]])
def test_main_warns_on_stderr_only_outside_the_checkout(patched, monkeypatch, capsys, argv):
    out_code, out_stdout, out_stderr = _run(monkeypatch, capsys, patched["elsewhere"], argv)
    in_code, in_stdout, in_stderr = _run(monkeypatch, capsys, patched["checkout"], argv)

    lines = out_stderr.splitlines()
    assert len(lines) == 1
    assert lines[0].startswith("WARNING: package checkout is")
    assert str(patched["checkout"]) in lines[0] and str(patched["elsewhere"]) in lines[0]
    assert in_stderr == ""
    assert out_stdout == in_stdout
    assert out_code == in_code == 0


def test_warning_never_changes_a_failing_exit_code(patched, monkeypatch, capsys):
    monkeypatch.setattr(refresh, "parametric_workflow_ids", lambda: ["always_stale"])
    monkeypatch.setattr(refresh, "refresh_status",
                        lambda wid: {"stale": True, "reason": "basis changed"})
    out_code, out_stdout, out_stderr = _run(monkeypatch, capsys, patched["elsewhere"], [])
    in_code, in_stdout, in_stderr = _run(monkeypatch, capsys, patched["checkout"], [])

    assert out_code == in_code == 1
    assert out_stdout == in_stdout
    assert len(out_stderr.splitlines()) == 1
    assert out_stderr.startswith("WARNING: package checkout is") and in_stderr == ""


def test_unavailable_working_directory_warns_without_crashing(patched, monkeypatch, capsys):
    def no_cwd(*_args, **_kwargs):
        raise OSError("working directory removed")

    monkeypatch.setattr(Path, "cwd", classmethod(no_cwd))
    code = refresh.main([])
    lines = capsys.readouterr().err.splitlines()

    assert code == 0
    assert len(lines) == 1
    assert lines[0].startswith("WARNING: package checkout is")
    assert "working directory is unavailable" in lines[0]
