"""Input defect found by the module-report code review (#7863)."""

import pytest

from tests.hydrodynamics.rao_analysis.test_rao_checks_36 import LENGTH, _vessel
from digitalmodel.hydrodynamics.rao_analysis import rao_checks as rc


@pytest.mark.parametrize("factor", [True, False])
def test_boolean_heading_factor_is_refused(factor):
    # True was read as 1 and False refused only by the range test.
    with pytest.raises(ValueError, match="minimum_heading_factor"):
        rc.check_phases(_vessel(), body_length_m=LENGTH, phase_tolerance_deg=10.0,
                        minimum_heading_factor=factor)
