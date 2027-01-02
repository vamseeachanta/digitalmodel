"""Stage durations of the modular generator's ``Simulation`` schema (#7105).

The FOWT builders pass ``stages`` to this schema unchanged. On main a NaN or
infinite stage duration was accepted: ``nan <= 0`` and ``inf <= 0`` are both
false, so the positive-duration check let them through into the model file.
"""

from __future__ import annotations

import math

import pytest
from pydantic import ValidationError

from digitalmodel.solvers.orcaflex.modular_generator.schema.simulation import Simulation


def test_finite_positive_stages_are_kept():
    assert Simulation(stages=[10, 100]).stages == [10, 100]
    assert Simulation(stages=[0.5]).stages == [0.5]


@pytest.mark.parametrize("bad", [math.nan, math.inf, -math.inf])
def test_non_finite_stage_is_refused(bad):
    with pytest.raises(ValidationError, match="Stage 1 duration must be finite"):
        Simulation(stages=[10, bad])


@pytest.mark.parametrize("bad", [0, -5.0])
def test_non_positive_stage_is_still_refused(bad):
    with pytest.raises(ValidationError, match="Stage 0 duration must be positive"):
        Simulation(stages=[bad, 100])
