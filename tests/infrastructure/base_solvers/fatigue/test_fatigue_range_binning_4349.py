"""FatigueAnalysisComponents VIV histograms bin the stress range (#4349).

The combined_fatigue sheet is read by BS7910_critical_flaw_limits.py, which
takes each bin midpoint as a stress range and each count as a half cycle.
"""

import pandas as pd
import pytest

from digitalmodel.infrastructure.base_solvers.fatigue.fatigue_analysis_components import (
    FatigueAnalysisComponents,
)
from digitalmodel.infrastructure.base_solvers.viv.viv_fatigue_analysis_components import (
    VIVFatigueAnalysisComponents,
)


def _components(cls, rms_stress):
    components = cls.__new__(cls)
    components.cfg = {"histogram": {"shear7": {"range": [0, 40], "bins": 5}}}
    components.shear7_bins = list(range(0, 40, 5))
    components.viv_plt_df_array = [
        pd.DataFrame({"x/L": [0.0, 1.0], "RMS Stress": [rms_stress, rms_stress]})
    ]
    return components


def test_viv_histogram_counts_two_half_cycles_at_the_stress_range():
    # RMS 10: range 2 sqrt(2) x 10 = 28.284 lies in [25, 30); amplitude 14.142 does not.
    counts = _components(FatigueAnalysisComponents, 10_000.0).get_histogram_object_at_shear7_x_by_L_from_viv_run(0, 0.5)

    assert counts == [0, 0, 0, 0, 0, 2, 0, 0]


@pytest.mark.parametrize("rms_stress", [0.0, 3_000.0, 10_000.0, 14_142.0])
def test_viv_histogram_matches_the_viv_class(rms_stress):
    sibling = _components(FatigueAnalysisComponents, rms_stress)
    viv = _components(VIVFatigueAnalysisComponents, rms_stress)

    assert sibling.get_histogram_object_at_shear7_x_by_L_from_viv_run(0, 0.5) == (
        viv.get_histogram_object_at_shear7_x_by_L_from_viv_run(0, 0.5)
    )


def test_viv_histogram_range_above_the_top_edge_raises():
    # RMS 15: range 42.426 exceeds the upper edge 40.
    with pytest.raises(ValueError, match="outside histogram bins"):
        _components(FatigueAnalysisComponents, 15_000.0).get_histogram_object_at_shear7_x_by_L_from_viv_run(0, 0.5)
