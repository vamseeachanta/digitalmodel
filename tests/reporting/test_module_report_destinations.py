# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Report destinations must not consume unrelated files."""

import datetime
import os
from pathlib import Path
import subprocess
import sys

import numpy as np
import pytest

ROOT = Path(__file__).resolve().parents[2]


@pytest.mark.parametrize("module", ["control_systems", "foam_system", "riser_study", "riser_results"])
@pytest.mark.parametrize("destination", ["", "  ", ".", "missing/.."])
def test_bad_destination_preserves_readme(tmp_path, module, destination):
    work = tmp_path / "work"
    work.mkdir()
    readme = work / "README.md"
    readme.write_bytes(b"uncommitted edits\n")
    script = ROOT / f"scripts/reports/build_{module}_module_report.py"
    args = [sys.executable, str(script), "--output-dir", destination]
    if module == "foam_system":
        args.extend(["--scratch", str(tmp_path / "scratch")])
    result = subprocess.run(args, cwd=work, capture_output=True, text=True,
                            env={**os.environ, "PYTHONPATH": str(ROOT / "src")})
    assert readme.read_bytes() == b"uncommitted edits\n"
    assert list(work.iterdir()) == [readme]
    assert result.returncode != 0 and "output-dir" in result.stderr


@pytest.mark.parametrize("module", ["riser_results", "riser_study"])
@pytest.mark.parametrize("collision", [
    "unrelated", "missing-parent", "edited", "foreign", "symlink", "manifest-link",
])
def test_riser_destination_checked_before_any_write(tmp_path, collision, module):
    from scripts.reports import build_riser_results_module_report as report
    from scripts.reports import build_riser_study_module_report as other

    if module == "riser_study":
        report, other = other, report
    out = tmp_path / "report"
    if collision in {"unrelated", "missing-parent"}:
        out.mkdir()
        (out / "README.md").write_bytes(b"local notes")
    elif collision == "foreign":
        other.build(out)
    else:
        report.build(out)
        report.build(out)  # A clean rebuild is allowed.
        if collision == "edited":
            (out / "README.md").write_bytes(b"local edits")
        else:
            path = out / ("results.json" if collision == "symlink" else "manifest.json")
            target = tmp_path / "outside"
            path.rename(target)
            path.symlink_to(target)

    before = {p.name: p.read_bytes() for p in out.iterdir()}
    with pytest.raises(ValueError, match="output-dir"):
        report.build(out / "missing" / ".." if collision == "missing-parent" else out)
    assert {p.name: p.read_bytes() for p in out.iterdir()} == before


def test_riser_destination_cannot_hide_a_directory_link(tmp_path):
    from scripts.reports import build_riser_results_module_report as report

    out = tmp_path / "report"
    out.mkdir()
    (tmp_path / "link").symlink_to(out, target_is_directory=True)
    with pytest.raises(ValueError, match="output-dir"):
        report.build(tmp_path / "missing" / ".." / "link")
    assert not (tmp_path / "missing").exists()
    assert list(out.iterdir()) == []


BUILDERS = ["control_systems", "foam_system", "riser_study", "riser_results"]


def _build(module, tmp_path, destination):
    from scripts.reports import (build_control_systems_module_report, build_foam_system_module_report,
                                 build_riser_results_module_report, build_riser_study_module_report)

    report = {"control_systems": build_control_systems_module_report,
              "foam_system": build_foam_system_module_report,
              "riser_study": build_riser_study_module_report,
              "riser_results": build_riser_results_module_report}[module]
    if module == "foam_system":
        return report.build(tmp_path / "scratch", destination)
    return report.build(destination)


def _cwd_through_link(tmp_path, monkeypatch, readme):
    """Make the process report its cwd through a link, as Windows does for junctions and 8.3 names.

    On Linux os.getcwd() is already the resolved path, so the link spelling is injected; the
    directory is the same, its spelling differs from what resolve() returns.
    """
    real = tmp_path / "work"
    real.mkdir()
    if readme:
        (real / "README.md").write_bytes(b"uncommitted edits\n")
    link = tmp_path / "work-link"
    link.symlink_to(real, target_is_directory=True)
    monkeypatch.chdir(real)
    monkeypatch.setattr(os, "getcwd", lambda: str(link))
    assert Path.cwd() == link and Path(link).resolve() == real and Path(".").samefile(real)
    return real, link


@pytest.mark.parametrize("module", BUILDERS)
@pytest.mark.parametrize("readme", [True, False], ids=["readme", "empty"])
@pytest.mark.parametrize("spelling", [".", "link", "real"])
def test_cwd_reached_through_a_link_is_refused(tmp_path, monkeypatch, module, readme, spelling):
    real, link = _cwd_through_link(tmp_path, monkeypatch, readme)
    destination = {".": ".", "link": str(link), "real": str(real)}[spelling]
    before = {p.name: p.read_bytes() for p in real.iterdir()}
    with pytest.raises(ValueError, match="output-dir"):
        _build(module, tmp_path, destination)
    assert {p.name: p.read_bytes() for p in real.iterdir()} == before


@pytest.mark.parametrize("module", BUILDERS)
def test_other_directory_still_builds_under_a_linked_cwd(tmp_path, monkeypatch, module):
    real, _ = _cwd_through_link(tmp_path, monkeypatch, readme=False)
    _build(module, tmp_path, tmp_path / "out")
    assert sorted(p.name for p in (tmp_path / "out").iterdir()) == sorted(ARTIFACTS)
    assert list(real.iterdir()) == []


ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


@pytest.mark.parametrize("module", ["riser_results", "riser_study"])
@pytest.mark.parametrize("name", ARTIFACTS)
def test_linked_report_file_preserves_outside_notes(tmp_path, module, name):
    out = tmp_path / "out"
    out.mkdir()
    notes = tmp_path / "notes.md"
    notes.write_bytes(b"keep")
    target = out / name
    target.symlink_to("../notes.md")
    with pytest.raises(ValueError, match="output-dir"):
        _build(module, tmp_path, out)
    assert notes.read_bytes() == b"keep"
    assert target.is_symlink()
    assert list(out.iterdir()) == [target]


@pytest.mark.parametrize("kind", ["dangling", "hard", "directory"])
def test_riser_study_rejects_unsafe_manifest_before_first_write(tmp_path, kind):
    out = tmp_path / "out"
    out.mkdir()
    target = out / "manifest.json"
    notes = tmp_path / "notes.md"
    if kind == "dangling":
        target.symlink_to(notes)
    elif kind == "hard":
        notes.write_bytes(b"keep")
        target.hardlink_to(notes)
    else:
        target.mkdir()
    with pytest.raises(ValueError, match="output-dir"):
        _build("riser_study", tmp_path, out)
    assert list(out.iterdir()) == [target]
    if kind == "hard":
        assert notes.read_bytes() == b"keep"
    else:
        assert not notes.exists()


def test_riser_study_link_inserted_after_preflight_is_never_written_through(tmp_path, monkeypatch):
    from scripts.reports import build_riser_study_module_report as report

    out = tmp_path / "out"
    out.mkdir()
    notes = tmp_path / "notes.md"
    notes.write_bytes(b"keep")
    calculate = report.calculate

    def insert_link():
        (out / "README.md").symlink_to(notes)
        return calculate()

    monkeypatch.setattr(report, "calculate", insert_link)
    report.build(out)
    assert notes.read_bytes() == b"keep"
    assert not (out / "README.md").is_symlink()
    assert (out / "README.md").read_text(encoding="utf-8") == report.README


def test_riser_study_refuses_edited_manifest(tmp_path):
    out = tmp_path / "out"
    _build("riser_study", tmp_path, out)
    path = out / "manifest.json"
    edited = path.read_bytes().replace(b'"schema_version": 1', b'"schema_version": true')
    path.write_bytes(edited)
    with pytest.raises(ValueError, match="output-dir"):
        _build("riser_study", tmp_path, out)
    assert path.read_bytes() == edited


# Accepted domain of output_dir: a nonblank str or os.PathLike naming a directory other than
# the working directory. Non-path values are refused by Path() before any write.
NOT_PATHS = [
    None, True, np.bool_(True), np.int32(1), np.int64(1), np.timedelta64(1, "s"),
    np.datetime64("2026-01-01"), datetime.date(2026, 1, 1), datetime.time(),
    datetime.datetime(2026, 1, 1), datetime.timedelta(seconds=1), 1 + 2j, float("nan"),
    np.ma.masked, np.ma.masked_all((2, 1)), b".", "a\x00b", "\t\n",
]


@pytest.mark.parametrize("module", BUILDERS)
@pytest.mark.parametrize("value", NOT_PATHS, ids=repr)
def test_non_path_destination_is_refused_before_any_write(tmp_path, monkeypatch, module, value):
    work = tmp_path / "work"
    work.mkdir()
    monkeypatch.chdir(work)
    with pytest.raises((TypeError, ValueError)):
        _build(module, tmp_path, value)
    assert list(work.iterdir()) == []


@pytest.mark.parametrize("value", [*NOT_PATHS, ""], ids=repr)
def test_non_path_foam_scratch_is_refused_before_any_write(tmp_path, monkeypatch, value):
    from scripts.reports import build_foam_system_module_report as report

    monkeypatch.chdir(tmp_path)
    with pytest.raises((TypeError, ValueError)):
        report.build(value, tmp_path / "report")
    assert list(tmp_path.iterdir()) == []


@pytest.mark.parametrize("module", BUILDERS)
@pytest.mark.parametrize("where", ["destination", "parent"])
@pytest.mark.parametrize("prefix", [Path("."), Path("gone/..")], ids=["direct", "concealed"])
def test_broken_link_to_an_unrelated_directory_is_refused(tmp_path, monkeypatch, module, where, prefix):
    """A link to project/missing/.. is broken, yet non-strict resolve() reaches project."""
    monkeypatch.chdir(tmp_path)
    project = tmp_path / "project"
    project.mkdir()
    (project / "README.md").write_bytes(b"local notes\n")
    Path("out").symlink_to("project/missing/..", target_is_directory=True)
    assert not Path("out").exists() and Path("out").resolve() == project
    destination = prefix / "out"
    if where == "parent":
        destination /= "report"
    with pytest.raises(ValueError, match="output-dir"):
        _build(module, tmp_path, destination)
    assert {p.name: p.read_bytes() for p in project.iterdir()} == {"README.md": b"local notes\n"}
    assert sorted(p.name for p in tmp_path.iterdir()) == ["out", "project"]


@pytest.mark.parametrize("module", BUILDERS)
def test_intact_directory_link_still_builds(tmp_path, module):
    real = tmp_path / "real"
    real.mkdir()
    (tmp_path / "link").symlink_to(real, target_is_directory=True)
    _build(module, tmp_path, tmp_path / "link" / "report")
    assert sorted(p.name for p in (real / "report").iterdir()) == sorted(ARTIFACTS)


def _link_reports_its_own_id(monkeypatch):
    """Model a volume where os.stat through a directory link returns the link's own file ID.

    The reviewer saw this on a mounted-VHD Windows profile: samefile() is False for a link and
    its target while resolve() still names the same directory.
    """
    def key(path):
        here = Path(os.path.abspath(path))
        for part in (*reversed(here.parents), here):
            if part.is_symlink():
                return ("link", os.lstat(part).st_ino)
        return ("dir", os.stat(here).st_ino)

    monkeypatch.setattr(Path, "samefile", lambda self, other: key(self) == key(other))


@pytest.mark.parametrize("module", BUILDERS)
@pytest.mark.parametrize("spelling", ["relative", "absolute", "sibling"])
def test_cwd_reached_through_a_link_with_its_own_file_id_is_refused(tmp_path, monkeypatch, module, spelling):
    real = tmp_path / "work"
    real.mkdir()
    (real / "README.md").write_bytes(b"uncommitted edits\n")
    (real / "here").symlink_to(".", target_is_directory=True)
    (tmp_path / "wlink").symlink_to(real, target_is_directory=True)
    monkeypatch.chdir(real)
    _link_reports_its_own_id(monkeypatch)
    destination = {"relative": "here", "absolute": str(real / "here"),
                   "sibling": str(tmp_path / "wlink")}[spelling]
    assert not Path(destination).samefile(".") and Path(destination).resolve() == real.resolve()
    before = {p.name: p.read_bytes() for p in real.iterdir() if p.is_file()}
    with pytest.raises(ValueError, match="output-dir"):
        _build(module, tmp_path, destination)
    assert {p.name: p.read_bytes() for p in real.iterdir() if p.is_file()} == before
