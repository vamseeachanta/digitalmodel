"""gumbel_quantile refuses a probability outside (0, 1) (#6211).

x_p = loc - scale ln(-ln p) is defined for 0 < p < 1 only. Control, from the
metocean benchmark case extreme-gumbel-quantile-p90: loc 100 kN, scale 10 kN,
p = 0.9 gives 100 - 10 ln(-ln 0.9) = 122.503673 kN.
"""

import math

import pytest

from digitalmodel.drilling_riser.postprocess.extremes import gumbel_quantile


@pytest.mark.parametrize("p", [math.nan, 0.0, 1.0, 1.5, -0.1, math.inf])
def test_probability_outside_the_open_interval_is_refused(p):
    with pytest.raises(ValueError, match=r"^p must be"):
        gumbel_quantile(100.0, 10.0, p)


def test_control_p90():
    assert gumbel_quantile(100.0, 10.0, 0.9) == pytest.approx(122.503673, abs=5e-7)
    assert gumbel_quantile(100.0, 10.0, 0.9) == pytest.approx(100.0 - 10.0 * math.log(-math.log(0.9)), rel=1e-15)
