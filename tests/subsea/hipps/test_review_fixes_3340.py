# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Review findings F1 and F2 of the HIPPS module report (#3340).

Each test fails on the reviewed revision: F1 returned NaN or infinity as a
PFD, and F2 truncated a fractional SIL target to the lower whole level.
"""
import math

import pytest

from digitalmodel.subsea.hipps import SIL, classify_sil, pfd_avg_1oo1, pfd_avg_1oo2

NONFINITE = [math.nan, math.inf]


@pytest.mark.parametrize("bad", NONFINITE)
def test_f1_1oo1_refuses_nonfinite_rate_and_interval(bad):
    with pytest.raises(ValueError, match="lambda_du must be finite"):
        pfd_avg_1oo1(bad, 1000.0)
    with pytest.raises(ValueError, match="ti must be finite"):
        pfd_avg_1oo1(1e-6, bad)


@pytest.mark.parametrize("bad", NONFINITE)
def test_f1_1oo2_refuses_nonfinite_rate_and_interval(bad):
    with pytest.raises(ValueError, match="lambda_du must be finite"):
        pfd_avg_1oo2(bad, 1000.0, 0.1)
    with pytest.raises(ValueError, match="ti must be finite"):
        pfd_avg_1oo2(1e-6, bad, 0.1)


def test_f1_finite_inputs_unchanged():
    # lambda*ti/2 = 2e-6 * 1000 / 2 = 1e-3 (unchanged behaviour).
    assert pfd_avg_1oo1(2e-6, 1000.0) == pytest.approx(1e-3, rel=1e-15, abs=0)


@pytest.mark.parametrize("target", [2.7, 3.5, 0.1])
def test_f2_fractional_target_is_refused(target):
    with pytest.raises(ValueError, match="whole SIL level"):
        classify_sil(5e-4, target_sil=target)


@pytest.mark.parametrize("target", [3, 3.0, SIL.SIL3])
def test_f2_whole_targets_still_accepted(target):
    result = classify_sil(5e-4, target_sil=target)
    assert result.target_sil is SIL.SIL3 and result.meets_target is True
