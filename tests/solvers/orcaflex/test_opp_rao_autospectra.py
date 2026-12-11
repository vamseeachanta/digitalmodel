"""RAO from two autospectra is |H| = sqrt(S_y/S_x) without phase (#4275 item 21)."""

import numpy as np
import pandas as pd

from digitalmodel.solvers.orcaflex.opp_time_series_v2 import OPPTimeSeriesV2


def _spectra(ref_power, resp_power):
    freq = np.array([0.1, 0.2, 0.3])
    ref = pd.DataFrame({"frequency": freq, "power": ref_power})
    resp = pd.DataFrame({"frequency": freq, "power": resp_power})
    return ref, resp


def test_amplitude_is_square_root_of_power_ratio():
    # H = 2i: S_x = 1, S_y = |H|^2 = 4; the RAO amplitude is 2, not 4.
    ref, resp = _spectra(np.ones(3), np.full(3, 4.0))
    rao = OPPTimeSeriesV2()._calculate_rao(ref, resp)
    np.testing.assert_allclose(rao["amplitude"], 2.0, rtol=1e-12)
    np.testing.assert_allclose(rao["frequency"], [0.1, 0.2, 0.3])


def test_phase_is_not_reported_from_autospectra():
    # +90 and -90 degree transfers give identical autospectra, so phase is NaN.
    ref, resp = _spectra(np.ones(3), np.full(3, 4.0))
    rao = OPPTimeSeriesV2()._calculate_rao(ref, resp)
    assert np.all(np.isnan(rao["phase"]))
    assert np.all(np.isnan(rao["complex"]))
