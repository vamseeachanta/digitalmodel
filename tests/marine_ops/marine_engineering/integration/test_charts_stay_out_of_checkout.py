"""The chart-writing integration tests leave the checkout unchanged (issue #1142).

The five modules below each save charts and JSON through an ``output_dir``
fixture. They used to write into ``charts/`` beside this file, rewriting 24
tracked files on every run, so each test run left a dirty working tree. This
test runs them in a child pytest and checks that no file under ``charts/`` was
added, removed or changed.
"""

import hashlib
import os
import subprocess
import sys
from pathlib import Path

HERE = Path(__file__).resolve().parent
CHARTS = HERE / "charts"
CHART_MODULES = (
    "test_end_to_end_workflow.py",
    "test_hydro_rao_integration.py",
    "test_marine_eng_performance.py",
    "test_ocimf_mooring_integration.py",
    "test_wave_dynamics_integration.py",
)


def _snapshot(root: Path) -> dict:
    """Map every file under ``root`` to the SHA-256 of its bytes."""
    if not root.exists():
        return {}
    return {
        path.relative_to(root).as_posix(): hashlib.sha256(path.read_bytes()).hexdigest()
        for path in sorted(root.rglob("*"))
        if path.is_file()
    }


def test_chart_modules_write_nothing_into_the_checkout(tmp_path):
    before = _snapshot(CHARTS)
    env = dict(os.environ, MPLBACKEND="Agg")
    env.pop("PYTEST_XDIST_WORKER", None)
    result = subprocess.run(
        [
            sys.executable,
            "-m",
            "pytest",
            "-q",
            "-p",
            "no:cacheprovider",
            "-p",
            "no:xdist",
            "--basetemp",
            str(tmp_path / "basetemp"),
            *(str(HERE / name) for name in CHART_MODULES),
        ],
        cwd=HERE.parents[3],
        env=env,
        capture_output=True,
        text=True,
        timeout=600,
    )
    assert result.returncode == 0, result.stdout[-3000:] + result.stderr[-3000:]
    after = _snapshot(CHARTS)
    changed = sorted(
        name for name in before.keys() | after.keys() if before.get(name) != after.get(name)
    )
    assert changed == [], f"chart tests wrote into the checkout: {changed}"
