"""Issue #6299: assess_liquefaction refuses NaN, infinite or zero inputs.

A NumPy integer input must still give the Python-number answer.
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.geotechnical.liquefaction import assess_liquefaction

NAN, INF = math.nan, math.inf


# --- assess_liquefaction ---------------------------------------------------

def test_liquefaction_refuses_nan_blow_count():
    layer = {"depth_m": 5.0, "N1_60cs": NAN, "sigma_v_kpa": 90.0, "sigma_v_eff_kpa": 60.0}
    with pytest.raises(ValueError, match="N1_60cs"):
        assess_liquefaction(pga_g=0.3, magnitude=7.5, layers=[layer])
