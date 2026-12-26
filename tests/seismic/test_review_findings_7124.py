# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Code-review findings of the seismic module report (#7124)."""

import math

import numpy as np
import pytest

from digitalmodel.seismic.sdof import integrate_sdof
from digitalmodel.seismic.spectrum import elastic_response_spectrum, intensity_measures

TIME = np.arange(0.0, 10.0 + 1e-9, 0.01)


@pytest.mark.parametrize("amplitude", [1e-200, 1e200])
def test_d5_95_of_a_constant_record_is_independent_of_amplitude(amplitude):
    """Hand value: a constant record has a linear Husid curve, D5-95 = 0.9 x 10 s."""
    acc = np.full_like(TIME, amplitude)
    if amplitude > 1.0:
        # pi/(2g) x A² x 10 s is above the float range: refuse, do not return inf.
        with pytest.raises(ValueError, match="Arias"):
            intensity_measures(TIME, acc)
        return
    result = intensity_measures(TIME, acc)
    assert result.significant_duration_5_95_s == pytest.approx(9.0, rel=1e-12)
    assert result.cav_m_s == pytest.approx(amplitude * 10.0, rel=1e-12)


def test_constant_record_intensity_measures_by_hand():
    """A = 2 m/s², 10 s: Ia = pi/(2 x 9.80665) x 4 x 10, CAV = 20 m/s, D5-95 = 9 s."""
    result = intensity_measures(TIME, np.full_like(TIME, 2.0))
    assert result.arias_intensity_m_s == pytest.approx(math.pi / (2 * 9.80665) * 40.0, rel=1e-12)
    assert result.cav_m_s == pytest.approx(20.0, rel=1e-12)
    assert result.significant_duration_5_95_s == pytest.approx(9.0, rel=1e-12)


@pytest.mark.parametrize("call", [
    lambda: intensity_measures([str(t) for t in TIME[:3]], [1.0, 1.0, 1.0]),
    lambda: intensity_measures(TIME[:3], [True, False, True]),
    lambda: intensity_measures(TIME[:3], [1.0, 1.0, 1.0], gravity_m_s2=True),
    lambda: intensity_measures(TIME[:3], [1.0, 1.0, 1.0], gravity_m_s2="9.81"),
    lambda: elastic_response_spectrum(TIME, np.ones_like(TIME), ["1.0"]),
    lambda: elastic_response_spectrum(TIME, np.ones_like(TIME), [True]),
    lambda: elastic_response_spectrum(TIME, np.ones_like(TIME), [1.0], damping_ratio="0.05"),
    lambda: integrate_sdof(TIME, np.ones_like(TIME), natural_period_s="1.0"),
    lambda: integrate_sdof(TIME, np.ones_like(TIME), natural_period_s=1.0, damping_ratio=True),
])
def test_text_and_boolean_inputs_are_refused(call):
    """Text and booleans were cast to numbers (True became a 1 s period or 100 % damping)."""
    with pytest.raises((TypeError, ValueError)):
        call()
