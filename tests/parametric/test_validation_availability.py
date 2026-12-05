"""Validation availability is distinct from a measured zero error (#2118).

A finite ``max_rel_error`` of zero is measured validation only when the
generator's held-out metadata is present: ``metric == "max_rel_error"`` and a
positive ``n_holdout``. A bare zero (the bridge default) or an absent record is
unavailable validation.
"""

from __future__ import annotations

import math
from pathlib import Path

import pandas as pd
import pytest

from digitalmodel.parametric.atlas import Atlas, Axis

REPO_ROOT = Path(__file__).resolve().parents[2]
ATLAS_ROOT = REPO_ROOT / "atlases"


def _atlas(validation: dict) -> Atlas:
    axis = Axis(name="x", grid=[1.0, 2.0, 3.0])
    grid = pd.DataFrame({"x": [1.0, 2.0, 3.0], "y": [2.0, 4.0, 6.0]})
    return Atlas(
        basename="synthetic",
        atlas_id="000000000000",
        physics="linear",
        response="y",
        axes=[axis],
        grid=grid,
        validation=validation,
    )


MEASURED_ZERO = {"metric": "max_rel_error", "max_rel_error": 0.0, "n_holdout": 2}


def test_measured_zero_with_holdout_evidence_is_available():
    atlas = _atlas(dict(MEASURED_ZERO))
    assert atlas.validation_available is True
    assert atlas.max_rel_error == 0.0


@pytest.mark.parametrize(
    "validation",
    [
        pytest.param({}, id="absent"),
        pytest.param({"max_rel_error": 0.0}, id="bridge-bare-zero"),
        pytest.param({"metric": "max_rel_error", "max_rel_error": 0.0},
                     id="no-holdout-count"),
        pytest.param({**MEASURED_ZERO, "n_holdout": 0}, id="zero-holdouts"),
        pytest.param({**MEASURED_ZERO, "n_holdout": True}, id="bool-holdouts"),
        pytest.param({**MEASURED_ZERO, "metric": None}, id="null-metric"),
        pytest.param({**MEASURED_ZERO, "max_rel_error": None}, id="null-error"),
        pytest.param({**MEASURED_ZERO, "max_rel_error": math.nan}, id="nan-error"),
        pytest.param({**MEASURED_ZERO, "max_rel_error": math.inf}, id="inf-error"),
        pytest.param({**MEASURED_ZERO, "max_rel_error": -0.1}, id="negative-error"),
        pytest.param({**MEASURED_ZERO, "max_rel_error": "0.0"}, id="string-error"),
    ],
)
def test_missing_or_invalid_evidence_is_unavailable(validation):
    assert _atlas(validation).validation_available is False


def test_property_is_read_only():
    atlas = _atlas(dict(MEASURED_ZERO))
    with pytest.raises(AttributeError):
        atlas.validation_available = False  # type: ignore[misc]


def test_committed_atlases_classified_by_their_evidence():
    """Computed atlases carry generator holdout metadata; the four synthetic
    placeholder libraries carry none and report unavailable validation."""
    libraries = {
        "diffraction_library",
        "drilling_riser_drift_off",
        "drilling_riser_envelope",
        "orcaflex_library",
    }
    seen = set()
    for default in sorted(ATLAS_ROOT.glob("*/default.txt")):
        name = default.parent.name
        atlas = Atlas.load(ATLAS_ROOT, name)
        seen.add(name)
        expected = name not in libraries
        assert atlas.validation_available is expected, name
    assert libraries <= seen
