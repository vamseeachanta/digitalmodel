# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Report destinations must not consume unrelated files."""

import os
from pathlib import Path
import subprocess
import sys

import pytest

ROOT = Path(__file__).resolve().parents[2]


@pytest.mark.parametrize("module", ["control_systems", "foam_system", "riser_study", "riser_results"])
@pytest.mark.parametrize("destination", ["", "  ", "."])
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


@pytest.mark.parametrize("collision", ["unrelated", "edited", "foreign", "symlink", "manifest-link"])
def test_riser_destination_checked_before_any_write(tmp_path, collision):
    from scripts.reports import build_riser_results_module_report as report
    from scripts.reports import build_riser_study_module_report as other

    out = tmp_path / "report"
    if collision == "unrelated":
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
        report.build(out)
    assert {p.name: p.read_bytes() for p in out.iterdir()} == before
