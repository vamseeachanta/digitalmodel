"""Build package-data fixtures offline in a private tree for each worker."""

from pathlib import Path
import shutil
import subprocess
import sys

import pytest


@pytest.fixture(scope="session")
def naval_wheel(tmp_path_factory):
    """Use the project's declared build backend and the test extra (#2617)."""
    root = Path(__file__).resolve().parents[2]
    project = tmp_path_factory.mktemp("naval-wheel")
    shutil.copytree(
        root / "src", project / "src",
        ignore=shutil.ignore_patterns("__pycache__", "*.egg-info"),
    )
    for name in ("pyproject.toml", "README.md", "LICENSE", "MANIFEST.in"):
        shutil.copy2(root / name, project / name)
    subprocess.run(
        [sys.executable, "-I", "-c",
         "from setuptools.build_meta import build_wheel; build_wheel('dist')"],
        cwd=project,
        check=True,
    )
    wheel, = (project / "dist").glob("*.whl")
    return wheel
