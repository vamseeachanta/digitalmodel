"""NumPy scalar inputs to orcaflex.viv_screening (issue #6234).

NumPy integer scalars are not subclasses of ``int``; they are valid numbers,
counts and mode numbers. Basis: V_R = U / (f_n D) (DNV-RP-C205 Oct 2010
Sec. 9.1); pinned-pinned beam f_n = n^2 f_1.
"""


import numpy as np
import pytest

from digitalmodel.orcaflex.viv_screening import (
    BeamProperties,
    VIVScreeningInput,
    estimate_response_amplitude,
    strouhal_number,
    viv_screening,
)

INT_TYPES = (np.int32, np.int64, np.uint8)


def _beam():
    return BeamProperties(length=30.0, outer_diameter=0.3239, inner_diameter=0.2921,
                          youngs_modulus=207e9, mass_per_length=200.0)


@pytest.mark.parametrize("np_int", (np.int32, np.int64))
def test_strouhal_numpy_integer_reynolds(np_int):
    st = strouhal_number(np_int(100000))
    assert st == 0.20
    assert type(st) is float


def test_strouhal_numpy_float32_reynolds():
    assert strouhal_number(np.float32(1e5)) == 0.20


@pytest.mark.parametrize("np_int", INT_TYPES)
def test_reduced_velocity_numpy_integer_frequency(np_int):
    viv = VIVScreeningInput(outer_diameter=0.3239, current_speed=0.8)
    res = viv.check_reduced_velocity(np_int(1))
    assert res["reduced_velocity"] == pytest.approx(0.8 / 0.3239, abs=1e-3)


@pytest.mark.parametrize("np_int", INT_TYPES)
def test_beam_mode_numpy_integer(np_int):
    beam = _beam()
    f1 = beam.natural_frequency(1)
    f2 = beam.natural_frequency(mode=np_int(2))
    assert f2 == pytest.approx(4.0 * f1, rel=1e-12)
    assert f2 == pytest.approx(3.037666, rel=1e-5)
    assert type(f2) is float


@pytest.mark.parametrize("np_int", INT_TYPES)
def test_natural_frequencies_numpy_integer_count(np_int):
    rows = _beam().natural_frequencies(n_modes=np_int(2))
    assert [r["mode"] for r in rows] == [1, 2]
    assert all(type(r["mode"]) is int for r in rows)


@pytest.mark.parametrize("np_int", INT_TYPES)
def test_viv_screening_numpy_integer_count(np_int):
    viv = VIVScreeningInput(outer_diameter=0.3239, current_speed=0.8)
    result = viv_screening(viv, _beam(), n_modes=np_int(3))
    assert result.modes_checked == 3


def test_response_amplitude_numpy_integer_inputs():
    expected = estimate_response_amplitude(6.0, 0.3, 1.0)
    assert estimate_response_amplitude(np.int64(6), np.float32(0.3), np.int32(1)) == expected


@pytest.mark.parametrize("bad", [np.float64("nan"), np.float64("inf"), float("nan"),
                                 True, np.bool_(True), "1", 1 + 0j, None])
def test_frequency_still_refuses_non_numbers(bad):
    viv = VIVScreeningInput(outer_diameter=0.3239, current_speed=0.8)
    with pytest.raises(ValueError, match="natural_freq must be finite and positive"):
        viv.check_reduced_velocity(bad)


@pytest.mark.parametrize("bad", [np.int64(0), np.int32(-1), np.float64(2.0), 2.0,
                                 True, np.bool_(True), np.float64("nan"), "2"])
def test_mode_still_refuses_non_integers(bad):
    with pytest.raises(ValueError, match="mode must be a positive integer"):
        _beam().natural_frequency(mode=bad)
    with pytest.raises(ValueError, match="n_modes must be a positive integer"):
        _beam().natural_frequencies(n_modes=bad)
