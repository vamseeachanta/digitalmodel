"""Run one BuckPy JSON request in a dedicated Python environment."""

import os
import subprocess
from pathlib import Path

PINS = {"buckpy": "0.1.4", "numpy": "1.26.4", "numba": "0.59.0",
        "scipy": "1.12.0", "pandas": "2.2.1"}

if __name__ == "__main__":
    worker = Path(__file__).resolve().parents[1] / "oss_pilots/buckpy_gpl_worker.py"
    python = os.environ.get("DIGITALMODEL_BUCKPY_PYTHON")
    command = [python] if python else ["uv", "run", "--no-project", "--isolated", "--python", "3.11"]
    if not python:
        for package, version in PINS.items():
            command.extend(["--with", f"{package}=={version}"])
        command.append("python")
    raise SystemExit(subprocess.call([*command, str(worker)]))
