"""sagbend_check refuses a dynamic factor that is not positive (issue 6425).

Before the fix a factor of 0 dropped the bending strain and reported a lower
utilisation; a negative factor was refused under the name ``bending_strain``.
The accepted domain now matches ``overbend_check``: a finite real scalar > 0.
"""

import math

import numpy as np
import pytest

from digitalmodel.installation.pipelay.ils.criteria import overbend_check, sagbend_check
from digitalmodel.installation.pipelay.ils.section import PipeSection

SECTION = PipeSection(0.3239, 0.3239 / 20, 450e6)
ARGS = dict(bending_strain=1e-4, effective_tension_n=5e5, depth_m=300.0, section=SECTION)


@pytest.mark.parametrize("factor", [0.0, 0, -0.0, np.int32(0), np.float64(0.0)])
def test_zero_factor_refused(factor):
    with pytest.raises(ValueError, match="dynamic_factor must be finite and positive"):
        sagbend_check("s", **ARGS, dynamic_factor=factor)


@pytest.mark.parametrize("factor", [-1.0, np.int32(-2), -1e-12])
def test_negative_factor_refused_under_its_own_name(factor):
    with pytest.raises(ValueError, match="dynamic_factor"):
        sagbend_check("s", **ARGS, dynamic_factor=factor)


@pytest.mark.parametrize("factor", [math.nan, math.inf, -math.inf, np.float64("nan")])
def test_non_finite_factor_refused(factor):
    with pytest.raises(ValueError, match="dynamic_factor"):
        sagbend_check("s", **ARGS, dynamic_factor=factor)


@pytest.mark.parametrize("factor", [None, "1.0", True])
def test_non_number_factor_refused(factor):
    with pytest.raises(TypeError, match="dynamic_factor"):
        sagbend_check("s", **ARGS, dynamic_factor=factor)


@pytest.mark.parametrize("factor", [0.0, -1.0])
def test_same_domain_as_overbend_check(factor):
    with pytest.raises(ValueError, match="dynamic_factor must be finite and positive"):
        overbend_check("o", bending_strain=1e-4, tension_n=5e5, section=SECTION,
                       grade="X65", analysis="static",
                       dynamic_factor=factor)


@pytest.mark.parametrize("factor", [1.0, np.int32(1), np.float64(1.0)])
def test_unit_factor_unchanged(factor):
    check = sagbend_check("s", **ARGS, dynamic_factor=factor)
    assert check.utilisation == pytest.approx(0.1483, abs=5e-5)


def test_positive_factor_scales_bending():
    low = sagbend_check("s", **ARGS, dynamic_factor=1.0).utilisation
    high = sagbend_check("s", **ARGS, dynamic_factor=1.2).utilisation
    assert high > low
