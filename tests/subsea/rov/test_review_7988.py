"""Code-review fixes from the subsea/rov module report (#7988)."""

import math

import numpy as np
import pytest

from digitalmodel.subsea.rov import scatter_operability, seastate_operability

INF, NAN = math.inf, math.nan


@pytest.mark.parametrize("hs, hs_limit, alpha", [
    (1.0, INF, 1.0),   # F1: an infinite limit made every finite sea state operable
    (NAN, 2.0, 1.0),
    (1.0, NAN, 1.0),
    (INF, 2.0, 1.0),
])
def test_seastate_refuses_non_finite_inputs(hs, hs_limit, alpha):
    with pytest.raises(ValueError):
        seastate_operability(hs, hs_limit, alpha)


@pytest.mark.parametrize("probability", [NAN, INF])
def test_scatter_refuses_non_finite_probability(probability):
    """F2: a NaN or infinite weight gave operability_pct = nan without an error."""
    with pytest.raises(ValueError):
        scatter_operability([{"hs": 1.0, "probability": probability}], 2.0)


def test_scatter_uses_the_same_tie_rule_as_single_sea_state():
    """F3: Hs = 2.000000000001 m against 2 m is operable in the single check
    (equality to 1e-9 relative, common.limits.within_limit) and must count in the scatter."""
    hs = 2.0 + 1e-12
    assert seastate_operability(hs, 2.0).operable
    result = scatter_operability([{"hs": hs, "probability": 1.0}], 2.0)
    assert (result.n_operable, result.operability_pct) == (1, 100.0)


def test_scatter_multiplies_float32_inputs_at_single_screen_precision():
    limit, alpha = np.float32(2.8), np.float32(0.84)
    # The supplied values multiply to 2.3519998865 m, outside the 1e-9 tie.
    result = scatter_operability([{"hs": 2.352, "probability": 1.0}], limit, alpha)
    assert not seastate_operability(2.352, limit, alpha).operable
    assert (result.n_operable, result.operability_pct) == (0, 0.0)
    assert result.hs_oplim == float(limit) * float(alpha)


def test_scatter_float32_height_above_tolerance():
    # float32(1.6) is 1.600000023841858 m, more than 1.6e-9 m above the limit.
    hs = np.float32(1.6)
    assert not seastate_operability(hs, 1.6).operable
    result = scatter_operability([{"hs": hs, "probability": 1}], 1.6)
    assert (result.n_operable, result.operability_pct) == (0, 0.0)
