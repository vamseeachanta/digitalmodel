# ABOUTME: Golden-row tests for the analytical tank-sloshing engine.

"""Tests for digitalmodel.hydrodynamics.sloshing (analytical sloshing screen)."""

import math

import numpy as np
import pytest

from digitalmodel.hydrodynamics import sloshing as s


def test_rectangular_fundamental_period_golden():
    # L = 40 m, fill = 20 m; linear potential-flow first antisymmetric mode.
    periods = s.rectangular_tank_periods(length=40.0, fill_depth=20.0, n_modes=3)
    assert periods[0] == pytest.approx(7.4757, abs=1e-3)
    # modes are ordered longest-first
    assert periods[0] > periods[1] > periods[2]


def test_rectangular_deep_water_asymptote():
    # h >> L => tanh -> 1 => T1 -> 2*pi/sqrt(g*pi/L)
    t1 = s.rectangular_tank_periods(length=40.0, fill_depth=400.0, n_modes=1)[0]
    deep = 2.0 * math.pi / math.sqrt(s.G_STD * math.pi / 40.0)
    assert t1 == pytest.approx(deep, rel=1e-6)


def test_cylindrical_fundamental_period_golden():
    # D = 40 m, fill = 20 m; m=1 family, eps_11 = 1.8412.
    periods = s.cylindrical_tank_periods(diameter=40.0, fill_depth=20.0, n_modes=3)
    assert periods[0] == pytest.approx(6.7814, abs=1e-3)


def test_api650_convective_period_golden():
    # API 650 Annex E: Tc = 1.8 Ks sqrt(D), Ks = 0.578/sqrt(tanh(3.68 H/D)).
    tc = s.api650_convective_period(diameter=40.0, fill_height=20.0)
    assert tc == pytest.approx(6.7482, abs=1e-3)


def test_horizontal_cylinder_halffull_golden():
    # Equivalent-rectangle: half-full circle -> Omega^2 = omega^2 R/g = 1.325
    # (McIver benchmark; D = 40 m -> fundamental period 7.795 s).
    T = s.horizontal_cylinder_periods(diameter=40.0, fill_fraction=0.5, n_modes=1)[0]
    assert T == pytest.approx(7.795, abs=2e-3)
    omega_sq = (2 * math.pi / T) ** 2
    assert omega_sq * 20.0 / s.G_STD == pytest.approx(1.325, abs=2e-3)


def test_oval_reduces_to_horizontal_cylinder():
    # width == height == diameter must equal the horizontal-cylinder case.
    a = s.oval_tank_periods(width=40.0, height=40.0, fill_fraction=0.5, n_modes=1)[0]
    b = s.horizontal_cylinder_periods(diameter=40.0, fill_fraction=0.5, n_modes=1)[0]
    assert a == pytest.approx(b, rel=1e-9)


def test_oval_midfill_accuracy():
    # Elliptical AR=1.49 (width 0.52, height 0.35): equivalent-rectangle is
    # within a few % of the reference frequency at mid fill (F=0.7 -> ~1.209 Hz).
    T = s.oval_tank_periods(width=0.52, height=0.35, fill_fraction=0.7, n_modes=1)[0]
    assert (1.0 / T) == pytest.approx(1.209, rel=0.05)


def test_oval_fill_fraction_bounds():
    with pytest.raises(ValueError):
        s.oval_tank_periods(width=2.0, height=1.0, fill_fraction=0.0)
    with pytest.raises(ValueError):
        s.oval_tank_periods(width=2.0, height=1.0, fill_fraction=1.0)


def test_api650_agrees_with_potential_flow():
    # Cross-validation: API 650 convective period ~ potential-flow fundamental (<1%).
    tc = s.api650_convective_period(40.0, 20.0)
    t1 = s.cylindrical_tank_periods(40.0, 20.0, n_modes=1)[0]
    assert abs(tc - t1) / t1 < 0.01


def test_resonance_flag():
    # A 6.8 s excitation (near the cylindrical fundamental) must trip resonance.
    res = s.screen_tank(
        geometry="cylindrical", diameter=40.0, fill_depth=20.0,
        excitation_periods=[6.8], resonance_tolerance=0.15,
    )
    assert res.resonance is True
    assert res.resonant_periods and res.resonant_periods[0] == pytest.approx(6.7814, abs=1e-3)

    # A far-off excitation must NOT resonate.
    calm = s.screen_tank(
        geometry="cylindrical", diameter=40.0, fill_depth=20.0,
        excitation_periods=[15.0], resonance_tolerance=0.15,
    )
    assert calm.resonance is False


def test_router_serialises_plain_dict():
    out = s.router({"sloshing": {
        "geometry": "cylindrical", "diameter": 40.0, "fill_depth": 20.0,
        "excitation_periods": [12.0],
    }})
    assert out["geometry"] == "cylindrical"
    assert out["fundamental_period"] == pytest.approx(6.7814, abs=1e-3)
    assert out["convective_period"] == pytest.approx(6.7482, abs=1e-3)
    assert out["resonance"] is False


def test_input_validation():
    with pytest.raises(ValueError):
        s.rectangular_tank_periods(length=-1.0, fill_depth=20.0)
    with pytest.raises(ValueError):
        s.screen_tank(geometry="rectangular", fill_depth=20.0)  # missing length
    with pytest.raises(ValueError):
        s.screen_tank(geometry="spherical", fill_depth=20.0, diameter=10.0)


# --- #6298: non-finite sizes and g, and omega^2 underflow, are refused -----------


@pytest.mark.parametrize(
    "kwargs",
    [
        {"width": math.nan, "height": 4.0},
        {"width": 4.0, "height": math.nan},
        {"width": math.inf, "height": 4.0},
        {"width": 4.0, "height": math.inf},
        {"width": True, "height": 4.0},
        {"width": 4.0, "height": 4.0, "g": math.nan},
        {"width": 4.0, "height": 4.0, "g": math.inf},
        {"width": 4.0, "height": 4.0, "g": 0.0},
        {"width": 4.0, "height": 4.0, "g": -1.0},
    ],
)
def test_oval_refuses_nonfinite_or_nonpositive_sizes_and_g(kwargs):
    # Before #6298 these returned [nan], a period for a bool, or a math domain error.
    with pytest.raises(ValueError, match="must be a finite positive number"):
        s.oval_tank_periods(fill_fraction=0.5, n_modes=1, **kwargs)


@pytest.mark.parametrize(
    "args",
    [
        (math.inf, 0.5, 1),
        (math.nan, 0.5, 1),
        (True, 0.5, 1),
        (4.0, 0.5, 1, math.nan),
        (4.0, 0.5, 1, -1.0),
    ],
)
def test_horizontal_cylinder_refuses_bad_diameter_and_g(args):
    with pytest.raises(ValueError, match="must be a finite positive number"):
        s.horizontal_cylinder_periods(*args)


def test_rectangular_omega_sq_underflow_is_value_error():
    # A finite 1e200 m length makes omega^2 underflow to 0; before #6298 this
    # raised ZeroDivisionError.
    with pytest.raises(ValueError, match="omega"):
        s.rectangular_tank_periods(1e200, 5.0, n_modes=1)


def test_oval_omega_sq_underflow_is_value_error():
    # width 1e300 m, height 1 m: k ~ 3e-300 and k*h_eq ~ 2e-300, so omega^2
    # underflows to 0; before #6298 this raised ZeroDivisionError.
    with pytest.raises(ValueError, match="omega"):
        s.oval_tank_periods(width=1e300, height=1.0, fill_fraction=0.5, n_modes=1)


def test_ordinary_periods_unchanged_by_guard():
    # The guard changes only refused inputs: the McIver half-fill case and the
    # rectangular closed form keep their values.
    T = s.horizontal_cylinder_periods(diameter=40.0, fill_fraction=0.5, n_modes=1)[0]
    assert T == pytest.approx(7.795, abs=2e-3)
    k = math.pi / 10.0
    expected = 2.0 * math.pi / math.sqrt(s.G_STD * k * math.tanh(k * 5.0))
    assert s.rectangular_tank_periods(10.0, 5.0, n_modes=1)[0] == expected


# ---------------------------------------------------------------------------
# #6297: api650_convective_period refuses non-finite, bool and non-positive input
# ---------------------------------------------------------------------------


@pytest.mark.parametrize(
    "diameter, fill_height",
    [
        (math.nan, 20.0),
        (40.0, math.nan),
        (40.0, math.inf),
        (math.inf, 20.0),
        (True, True),
        (40.0, True),
        (0.0, 20.0),
        (40.0, -1.0),
        ("40", 20.0),
        (None, 20.0),
    ],
)
def test_api650_convective_period_refuses_bad_inputs(diameter, fill_height):
    with pytest.raises(ValueError):
        s.api650_convective_period(diameter, fill_height)


def test_api650_convective_period_refuses_underflowed_depth_ratio():
    # 3.68 * H / D underflows to 0, so tanh is 0 and Ks is undefined: refuse,
    # do not raise ZeroDivisionError.
    with pytest.raises(ValueError):
        s.api650_convective_period(1e300, 1e-300)


@pytest.mark.parametrize("field", ["diameter", "fill_height"])
@pytest.mark.parametrize("ticks", [20, "NaT"])
def test_api650_refuses_temporal_lengths(field, ticks):
    np = pytest.importorskip("numpy")
    dims = {"diameter": 40.0, "fill_height": 20.0}
    dims[field] = np.timedelta64(ticks, "ns")
    with pytest.raises(ValueError, match=field):
        s.api650_convective_period(**dims)
    with pytest.raises(ValueError):
        s.router({"geometry": "cylindrical", "diameter": dims["diameter"],
                  "fill_depth": dims["fill_height"], "excitation_periods": [6.4]})


def test_api650_convective_period_accepts_numpy_integers():
    np = pytest.importorskip("numpy")
    assert s.api650_convective_period(np.int64(40), np.int64(20)) == pytest.approx(
        s.api650_convective_period(40.0, 20.0), rel=1e-15
    )


@pytest.mark.parametrize("natural,drive", [(6.9, 6.), (np.uint64(9), np.uint64(10))])
def test_inclusive_resonance(natural, drive):
    assert s.resonance_check([natural], [drive]) == [natural]


def test_oval_period_is_for_an_ellipse_only():
    # Half ellipse area pi*a*b/2, free surface 2a.
    assert s.oval_tank_periods(6, 2, .5, 1) == pytest.approx(
        s.rectangular_tank_periods(6, math.pi / 4, 1))
    assert "obround" not in s.oval_tank_periods.__doc__


def test_excitation_iterator_retains_resonance():
    result = s.screen_tank("rectangular", 5, length=20, excitation_periods=iter([6.25]))
    assert result.resonance is True
