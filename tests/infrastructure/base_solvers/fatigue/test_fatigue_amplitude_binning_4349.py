"""Amplitude binning edges in FatigueAnalysisComponents (#4349, after the #4422 review).

The class bins the amplitude sqrt(2) x RMS / 1000 with one count per period (desk
ruling: basis and count unchanged). Bins are the lower edges range(0, 3, 1) plus the
configured upper edge 3: half-open [lo, hi), with the top bin closed [2, 3].
Each RMS input below gives the listed amplitude exactly in binary floating point.
"""

import math

import pandas as pd
import pytest

from digitalmodel.infrastructure.base_solvers.fatigue.fatigue_analysis_components import (
    FatigueAnalysisComponents,
)
from tests.infrastructure.base_solvers.fatigue.test_fatigue_viv_cycle_rate_4349 import run  # noqa: F401


def counts(analysis, rms, x_by_l=0):
    analysis.viv_plt_df_array = [pd.DataFrame({"x/L": [x_by_l], "RMS Stress": [rms]})]
    analysis.shear7_bins = [0, 1, 2]
    return analysis.get_histogram_object_at_shear7_x_by_L_from_viv_run(0, x_by_l)


@pytest.mark.parametrize(("rms", "amplitude", "expected"), [
    (0.0, 0.0, [0, 0, 0]),                    # sampled zero: no cycles
    (353.5533905932737, 0.5, [1, 0, 0]),
    (707.1067811865474, 1.0, [0, 1, 0]),      # edge: was in no bin
    (1060.6601717798212, 1.5, [0, 1, 0]),
    (1414.2135623730949, 2.0, [0, 0, 1]),     # edge: was in no bin
    (1767.7669529663688, 2.5, [0, 0, 1]),     # top bin: was IndexError
    (2121.3203435596424, 3.0, [0, 0, 1]),     # closed upper edge
], ids=["0.0", "0.5", "1.0", "1.5", "2.0", "2.5", "3.0"])
def test_amplitude_lands_in_one_half_open_bin(run, rms, amplitude, expected):
    analysis, _ = run
    assert 2**0.5 * (rms / 1000) == amplitude  # the class's own arithmetic, exact
    assert counts(analysis, rms) == expected


@pytest.mark.parametrize(("rms", "match"), [
    # Amplitude 3.4999999999999996 exceeds the 3.0 top edge.
    (2474.873734152916, r"outside histogram bins \[0, 3\]"),
    (-353.5533905932737, r"outside histogram bins \[0, 3\]"),
    (math.nan, r"not finite"),                                 # was all zeros
    (math.inf, r"not finite"),
], ids=["above-top-edge", "negative", "nan", "inf"])
def test_amplitude_outside_bins_or_not_finite_raises(run, rms, match):
    analysis, report = run
    with pytest.raises(ValueError, match=match) as exc:
        counts(analysis, rms, x_by_l=0.625)
    assert str(exc.value).endswith(f"in {report.with_suffix('.plt')} at x/L=0.625")


def test_nan_stress_is_not_a_zero_damage_run(run):
    analysis, report = run
    assert not report.exists()
    analysis.viv_plt_df_array = [pd.DataFrame({"x/L": [0], "RMS Stress": [math.nan]})]
    with pytest.raises(ValueError, match="not finite"):
        analysis.get_viv_histograms()


def test_docstring_states_amplitude_basis():
    doc = " ".join(FatigueAnalysisComponents.get_histogram_object_at_shear7_x_by_L_from_viv_run.__doc__.split())
    assert "amplitude (sqrt(2) x RMS) with one count per period" in doc
    assert "must not be combined with range-based histograms or range-based S-N curves" in doc
