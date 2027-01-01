"""Numeric and exact-value gates of the CFD smoke evidence validator (#2120)."""

from __future__ import annotations

import copy
import json
import math
from decimal import Decimal
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.solvers.openfoam.smoke_evidence import (
    EvidenceValidationError,
    main,
    validate_evidence,
)

_BUNDLE = (
    Path(__file__).resolve().parents[3]
    / "docs"
    / "api"
    / "cfd"
    / "synthetic-l-tank-smoke.json"
)


def _payload() -> dict:
    return json.loads(_BUNDLE.read_text(encoding="utf-8"))


def _set(payload: dict, path: str, value: object) -> None:
    *parents, last = path.split(".")
    target = payload
    for part in parents:
        target = target[int(part)] if isinstance(target, list) else target[part]
    target[int(last) if isinstance(target, list) else last] = value


def test_committed_bundle_passes_the_numeric_gates() -> None:
    payload = _payload()
    assert validate_evidence(payload) is payload


@pytest.mark.parametrize(
    ("path", "value"),
    [
        ("schema_version", True),
        ("bridge.schema_version", True),
        ("schema_version", 1.0),
        ("stages.0.return_code", False),
        ("bridge.commands.2.return_code", False),
        ("motion.axis", [False, False, True]),
        ("motion.axis.2", np.bool_(True)),
        ("motion.angle_radians", True),
        ("motion.angle_radians", "0.07"),
        ("motion.angle_radians", None),
        ("motion.angle_radians", float("nan")),
        ("motion.angle_radians", 0.0),
        ("motion.angle_radians", 1 + 0j),
        ("timing.tolerance", np.bool_(True)),
        ("timing.tolerance", None),
        ("motion.tolerance", "1.6e-06"),
        ("bridge.poly_mesh.file_count", None),
    ],
)
def test_wrong_type_or_boolean_is_refused(path: str, value: object) -> None:
    payload = _payload()
    _set(payload, path, value)
    with pytest.raises(EvidenceValidationError):
        validate_evidence(payload)


def test_float_copy_of_a_mirrored_mesh_count_is_refused() -> None:
    payload = _payload()
    count = payload["artifacts"]["poly_mesh"]["file_count"]
    payload["bridge"]["poly_mesh"]["file_count"] = float(count)
    with pytest.raises(EvidenceValidationError, match="artifacts"):
        validate_evidence(payload)


@pytest.mark.parametrize("tolerance", [0.010000000005, Decimal("0.010000000005")])
def test_near_step_cannot_widen_runner_end_time_tolerance(tolerance):
    payload = _payload()
    payload["timing"].update(expected_end_time=0.3, observed_end_time=0.310000000001,
                             tolerance=tolerance)
    with pytest.raises(EvidenceValidationError, match="timing evidence"):
        validate_evidence(payload)


@pytest.mark.parametrize("tolerance", [1e9, 2.0, 0.02, 5e-9, 1.5e-8])
def test_time_tolerance_must_be_a_timeprecision_step(tolerance: float) -> None:
    payload = _payload()
    payload["timing"]["tolerance"] = tolerance
    with pytest.raises(EvidenceValidationError, match="timePrecision"):
        validate_evidence(payload)


@pytest.mark.parametrize(
    "tolerance", [1.0, 10 ** (-8), 0.1**8, np.float64(1e-8), 1e-12]
)
def test_time_tolerance_on_a_power_of_ten_is_accepted(tolerance: float) -> None:
    payload = _payload()
    payload["timing"]["tolerance"] = tolerance
    assert validate_evidence(payload) is payload


@pytest.mark.parametrize(
    "displacement",
    [1.6e-8, 1e-8 * 1.6, 1.6e-06 * 1e-2, 0.0, 1e-9],
)
def test_displacement_on_or_below_the_runner_floor_is_refused(
    displacement: float,
) -> None:
    # The runner sets tolerance = 1e-6 * length and refuses a displacement
    # <= 1e-8 * length, so the floor is 1e-2 * tolerance (1.6e-8 here).
    payload = _payload()
    payload["motion"]["max_displacement"] = displacement
    with pytest.raises(EvidenceValidationError):
        validate_evidence(payload)


def test_displacement_just_above_the_runner_floor_is_accepted() -> None:
    payload = _payload()
    payload["motion"]["max_displacement"] = 1.7e-8
    assert validate_evidence(payload) is payload


def test_cli_reports_a_non_numeric_angle_instead_of_crashing(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    payload = copy.deepcopy(_payload())
    payload["motion"]["angle_radians"] = "0.07"
    evidence = tmp_path / "evidence.json"
    evidence.write_text(json.dumps(payload), encoding="utf-8")
    assert main([str(evidence)]) == 1
    assert "invalid smoke evidence" in capsys.readouterr().err
    assert math.isfinite(_payload()["motion"]["angle_radians"])
