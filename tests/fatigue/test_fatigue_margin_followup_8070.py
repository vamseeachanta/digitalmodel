"""Follow-up to #8070 (after-merge read): docstring locator and input domain."""

import datetime

import numpy as np
import pytest

from digitalmodel.fatigue.fatigue_margin import fatigue_margin_screen

BASE = dict(
    stress_amplitude_mpa=100.0, mean_stress_mpa=50.0, ultimate_strength_mpa=600.0,
    endurance_limit_mpa=300.0, surface_and_size_factors={"ka": 0.8},
    yield_strength_mpa=400.0, cycles=1e7,
)
NUMERIC = (
    "stress_amplitude_mpa", "mean_stress_mpa", "ultimate_strength_mpa",
    "endurance_limit_mpa", "kt", "cycles", "yield_strength_mpa",
    "notch_sensitivity", "fatigue_strength_fraction", "ka",
)
NOT_REAL = {
    "bool": True,
    "numpy bool": np.True_,
    "numpy timedelta": np.timedelta64(100),
    "timedelta": datetime.timedelta(days=1),
    "datetime": datetime.datetime(2026, 1, 1),
    "complex": 100 + 0j,
    "text": "100",
    "malformed text": "1e2x",
    "masked": np.ma.masked,
    "masked array": np.ma.array(100.0, mask=True),
}


def _call(name, value):
    kw = dict(BASE)
    if name == "ka":
        kw["surface_and_size_factors"] = {"ka": value}
    else:
        kw[name] = value
    return fatigue_margin_screen(**kw)


def test_docstring_cites_no_unchecked_figure_number():
    doc = fatigue_margin_screen.__doc__
    assert "6-18" not in doc
    assert "about 490 MPa" not in doc
    assert "70 kpsi (483 MPa)" in doc
    # 70 kpsi x 6.894757 MPa/kpsi = 482.633 MPa, rounded to 483 MPa.
    assert round(70 * 6.894757) == 483


@pytest.mark.parametrize("label", sorted(NOT_REAL))
@pytest.mark.parametrize("name", NUMERIC)
def test_non_real_inputs_refused(name, label):
    with pytest.raises(TypeError, match="real scalar"):
        _call(name, NOT_REAL[label])


@pytest.mark.parametrize("name", [n for n in NUMERIC if n != "yield_strength_mpa"])
def test_none_refused(name):
    with pytest.raises(TypeError, match="real scalar"):
        _call(name, None)


@pytest.mark.parametrize("name", NUMERIC)
def test_nan_refused(name):
    with pytest.raises(ValueError, match="finite"):
        _call(name, float("nan"))


def test_numpy_integers_match_floats():
    ref = fatigue_margin_screen(**BASE)
    r = fatigue_margin_screen(
        stress_amplitude_mpa=np.int64(100), mean_stress_mpa=np.int32(50),
        ultimate_strength_mpa=np.uint16(600), endurance_limit_mpa=np.int64(300),
        surface_and_size_factors={"ka": 0.8}, yield_strength_mpa=np.int64(400),
        cycles=np.int64(10_000_000), kt=np.int8(1), notch_sensitivity=np.int64(1),
        fatigue_strength_fraction=np.float32(0.9),
    )
    assert r["factor_of_safety"]["goodman"] == pytest.approx(ref["factor_of_safety"]["goodman"])
    # Goodman 1 / (100/240 + 50/600) = 2.0
    assert r["factor_of_safety"]["goodman"] == pytest.approx(2.0, rel=1e-6)


def test_empty_marin_mapping_takes_unit_factors():
    r = fatigue_margin_screen(**{**BASE, "surface_and_size_factors": {}})
    assert r["marin_product"] == 1.0
    # Se = 300: Goodman 1 / (100/300 + 50/600) = 2.4
    assert r["factor_of_safety"]["goodman"] == pytest.approx(2.4)


@pytest.mark.parametrize(
    "name,value",
    [("fatigue_strength_fraction", 0.0), ("fatigue_strength_fraction", 1.0000001),
     ("ka", 0.0), ("ka", 1.0000001), ("notch_sensitivity", -1e-9),
     ("notch_sensitivity", 1.0000001), ("stress_amplitude_mpa", 0.0)],
)
def test_range_limits_refused(name, value):
    with pytest.raises(ValueError):
        _call(name, value)


@pytest.mark.parametrize("name,value", [("fatigue_strength_fraction", 1.0), ("ka", 1.0),
                                        ("notch_sensitivity", 0.0)])
def test_range_limits_accepted(name, value):
    _call(name, value)
