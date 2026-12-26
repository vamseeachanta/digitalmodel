# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Input checks for ``flange_factors(K)``, ASME VIII-1 Fig 2-7.1.

K is the flange diameter ratio A/B, so it is a real number above 1. Before
the check, K = 1 and True raised a bare ZeroDivisionError, K <= 0 and False
a "math domain error", K in (0, 1) returned negative U, Y and Z, and NaN or
infinity returned NaN factors.
"""
import numpy as np
import pytest

from digitalmodel.structural.flange_analysis.factors import flange_factors


@pytest.mark.parametrize("K", [
    1, 1.0, np.float64(1.0), 0.5, 0, 0.0, -2.0,
    float("nan"), np.float64("nan"), float("inf"), float("-inf"),
    True, False, np.bool_(True),
])
def test_k_outside_its_domain_is_a_clear_value_error(K):
    with pytest.raises(ValueError, match=r"^K must be"):
        flange_factors(K)


# Values pinned from the code before the input check, compared exactly:
# the check must not move any result for a valid K.
PINNED = {
    23.5 / 18.25: (1.8026144515129425, 8.595231630966511, 7.82167797255202, 4.039064727687482),
    1.001: (1.9095680755503088, 2100.105722158769, 1911.100263956939, 1000.5002498752137),
    2: (1.50663781234314, 3.256103697005321, 2.9630611762818853, 1.6666666666666667),
    3.5: (1.0976755624728154, 1.7825500587165384, 1.6221244225294087, 1.1777777777777778),
    np.float64(1.5): (1.7106879075060077, 5.451642782162003, 4.961006028023527, 2.6),
}


@pytest.mark.parametrize("K", list(PINNED))
def test_valid_k_results_are_unchanged(K):
    factors = flange_factors(K)
    assert factors["K"] is K
    assert (factors["T"], factors["U"], factors["Y"], factors["Z"]) == PINNED[K]
