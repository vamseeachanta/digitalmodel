"""Issue 6233: strouhal_from_reynolds must accept NumPy numeric scalars."""
import math

import numpy as np
import pytest

from digitalmodel.subsea.viv_analysis import VortexSheddingAnalyzer


@pytest.mark.parametrize('reynolds', [
    np.int64(100000), np.int32(100000), np.uint32(100000),
    np.float32(1e5), np.float64(1e5), 100000, 1e5,
])
def test_numpy_scalar_reynolds_gives_smooth_strouhal(reynolds):
    st = VortexSheddingAnalyzer().strouhal_from_reynolds(reynolds, 'smooth')
    assert st == pytest.approx(0.2)
    assert type(st) is float


@pytest.mark.parametrize('reynolds', [
    True, False, np.bool_(True), np.float64(math.nan), np.float32(math.inf),
    np.int32(-5), np.int64(999), np.array([1e5]), '1e5', None, 1e5 + 0j,
])
def test_invalid_reynolds_still_refused(reynolds):
    with pytest.raises(ValueError, match='reynolds_number'):
        VortexSheddingAnalyzer().strouhal_from_reynolds(reynolds)
