"""Compare a single synthetic plate with an explicitly supplied external solver."""

import argparse
import json
import math
import os
import subprocess
import sys
from pathlib import Path
from tempfile import TemporaryDirectory

from digitalmodel.infrastructure.calculations.plate_buckling import (
    UltimateStrengthCalculator,
)

ROOT = Path(__file__).resolve().parents[2]
VECTORS = ROOT / "tests/fixtures/test_vectors/structural"
FIXTURE = VECTORS / "anybuckling_plate_comparison.json"
ORACLE = Path(__file__).resolve().with_name("anybuckling_oracle.py")
TIMEOUT = 30
REL_TOL = 1e-9

# The hand check only applies to this unreduced, uniform compression case.
SUPPORTED = {
    "case_id": "unstiffened-longitudinal-01",
    "width_mm": 600,
    "span_mm": 1000,
    "thickness_mm": 20,
    "youngs_modulus_mpa": 210000,
    "yield_mpa": 355,
    "poisson": 0.3,
    "material_factor": 1.15,
    "sigma_x1_mpa": 100,
    "sigma_x2_mpa": 100,
    "sigma_y1_mpa": 0,
    "sigma_y2_mpa": 0,
    "tau_xy_mpa": 0,
    "pressure_mpa": 0,
}


def _unique(pairs):
    obj = dict(pairs)
    if len(obj) != len(pairs):
        raise ValueError("duplicate JSON key")
    return obj


def _run_oracle(python: Path, case: dict) -> float:
    # Resolve the directory only. Two distinct venvs can symlink the same Python.
    if python.parent.resolve() == Path(sys.executable).parent.resolve():
        raise ValueError("supply a separate oracle interpreter")
    env = {k: v for k, v in os.environ.items() if not k.startswith(("GIT_", "PYTHON"))}
    with TemporaryDirectory() as scratch:
        proc = subprocess.run(
            [python.absolute(), "-I", ORACLE],
            input=json.dumps(case, allow_nan=False),
            cwd=scratch,
            env=env,
            text=True,
            capture_output=True,
            check=True,
            shell=False,
            timeout=TIMEOUT,
        )
    reply = json.loads(proc.stdout, object_pairs_hook=_unique)
    if not isinstance(reply, dict):
        raise ValueError("expected one JSON result object")
    value = reply.pop("utilization", None)
    expected = dict(case_id=case["case_id"], version="0.1.3", units="dimensionless")
    if reply != expected or type(value) not in (float, int):
        raise ValueError("invalid oracle result")
    if not 0 <= value <= sys.float_info.max:
        raise ValueError("oracle result must be finite and nonnegative")
    return value


def compare(python: Path, case: dict) -> dict[str, float]:
    """Check the external utilization against both the hand and repository values."""
    if case != SUPPORTED or any(isinstance(v, bool) for v in case.values()):
        raise ValueError("unsupported plate case")
    resistance = UltimateStrengthCalculator.calculate_dnv_longitudinal_resistance(
        yield_strength=case["yield_mpa"],
        youngs_modulus=case["youngs_modulus_mpa"],
        thickness=case["thickness_mm"],
        breadth=case["width_mm"],
        material_factor=case["material_factor"],
    )
    stress = case["sigma_x1_mpa"]
    hand = stress * case["material_factor"] / case["yield_mpa"]
    local = stress / resistance
    external = _run_oracle(python, case)
    values = dict(
        resistance_mpa=resistance, hand=hand, digitalmodel=local, anybuckling=external
    )
    if not all(math.isclose(external, ref, rel_tol=REL_TOL) for ref in (hand, local)):
        raise ValueError(f"utilizations disagree: {values}")
    return values


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--oracle-python", type=Path, required=True)
    args = parser.parse_args()
    try:
        with FIXTURE.open(encoding="utf-8") as stream:
            record = json.load(stream, object_pairs_hook=_unique)
        result = compare(args.oracle_python, record["inputs"])
        print(json.dumps(result, allow_nan=False))
    except subprocess.CalledProcessError as exc:
        parser.error(f"oracle exited with {exc.returncode}: {exc.stderr.strip()}")
    except (OSError, ValueError, subprocess.TimeoutExpired) as exc:
        parser.error(str(exc))
