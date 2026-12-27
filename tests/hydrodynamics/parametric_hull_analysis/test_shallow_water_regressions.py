"""Synthetic shallow-water inputs and independently matched heave ratios."""

from types import SimpleNamespace

import numpy as np
import pytest

from digitalmodel.hydrodynamics.parametric_hull_analysis.forward_speed import encounter_frequency
from digitalmodel.hydrodynamics.parametric_hull_analysis.models import (
    BankSlopeType, DepthClassification, PassingShipSweepEntry,
)
from digitalmodel.hydrodynamics.parametric_hull_analysis.passing_ship_sweep import pianc_operability_check
from digitalmodel.hydrodynamics.parametric_hull_analysis.shallow_water import (
    pianc_bank_clearance_width, validate_shallow_water_results,
)


def passing(depth, separation, speed, load):
    return PassingShipSweepEntry("ship", {}, separation, speed, depth, 0, load, load,
                                 DepthClassification.MEDIUM)


def test_boolean_loads():
    with pytest.raises(ValueError, match="peak"):
        pianc_operability_check([passing(30, 60, 2, True)], 1000, 2000)


@pytest.mark.parametrize("depth,width", [(9.15, 36), (7.32, 45)])
def test_decimal_depth_boundary(depth, width):
    assert pianc_bank_clearance_width(30, 6.1, depth, 10, BankSlopeType.STEEP) == width


def test_slope_names():
    assert pianc_bank_clearance_width(30, 10, 20, 13, "STEEP") == 39
    with pytest.raises(ValueError, match="slope"):
        pianc_bank_clearance_width(30, 10, 20, 13, None)


def bem(omega, names, diagonal):
    return SimpleNamespace(omegas=np.array(omega), dof_names=names,
                           added_mass=np.array([np.diag(d) for d in diagonal]))


def test_heave_indices():
    deep = bem([1], ["Heave", "Roll", "Pitch"], [[100, 200, 300]])
    shallow = bem([1], ["Roll", "Heave", "Pitch"], [[300, 200, 420]])
    result = validate_shallow_water_results(deep, shallow, 10, 20)
    assert result["capytaine_ratio"] == 2
    assert result["relative_error"] == pytest.approx(.6 / 1.4)


def test_heave_on_matching_frequencies():
    names = ["Surge", "Sway", "Heave"]
    deep = bem([1, 2], names, [[0, 0, 100], [0, 0, 200]])
    shallow = bem([2, 1], names, [[0, 0, 220], [0, 0, 120]])
    result = validate_shallow_water_results(deep, shallow, 10, 20)
    assert result["capytaine_ratio"] == pytest.approx((120/100 + 220/200)/2)
    shallow.omegas[0] = 3
    with pytest.raises(ValueError, match="frequenc"):
        validate_shallow_water_results(deep, shallow, 10, 20)


NAMES = ["Heave", "Roll", "Pitch"]


def heave_pair(deep_heave, shallow_heave=(140, 220, 140)):
    deep = bem([.5, .75, 1], NAMES, [[h, 0, 50] for h in deep_heave])
    shallow = bem([.5, .75, 1], NAMES, [[h, 0, 50] for h in shallow_heave])
    return deep, shallow


@pytest.mark.parametrize("missing", [np.nan, np.inf])
def test_missing_heave_sample_refused(missing):
    deep, shallow = heave_pair([100, missing, 100])
    with pytest.raises(ValueError, match="heave added mass"):
        validate_shallow_water_results(deep, shallow, 10, 20)
    deep, shallow = heave_pair([100, 100, 100], [140, missing, 140])
    with pytest.raises(ValueError, match="heave added mass"):
        validate_shallow_water_results(deep, shallow, 10, 20)


def test_complete_heave_samples():
    # Ratios 1.4, 2.2, 1.4: mean 5/3; error |5/3 - 1.4| / 1.4 = 4/21.
    deep, shallow = heave_pair([100, 100, 100])
    result = validate_shallow_water_results(deep, shallow, 10, 20)
    assert result["capytaine_ratio"] == pytest.approx(5 / 3)
    assert result["relative_error"] == pytest.approx(4 / 21)


def test_zero_deep_sample_unavailable():
    deep, shallow = heave_pair([100, 0, 100])
    result = validate_shallow_water_results(deep, shallow, 10, 20)
    assert np.isnan(result["capytaine_ratio"]) and np.isnan(result["relative_error"])


@pytest.mark.parametrize("omega", [[True, 2.0, 3.0], [.5, np.nan, 1.0],
                                   np.array([1, 2, 3], dtype="m8[s]")])
def test_invalid_heave_frequencies(omega):
    deep, shallow = heave_pair([100, 100, 100])
    deep.omegas = omega
    with pytest.raises(ValueError, match="frequenc"):
        validate_shallow_water_results(deep, shallow, 10, 20)


def test_int32_heave_values():
    deep, shallow = heave_pair([100, 100, 100])
    deep.added_mass = deep.added_mass.astype(np.int32)
    shallow.omegas = shallow.omegas.astype(np.float32)
    assert validate_shallow_water_results(deep, shallow, 10, 20)["capytaine_ratio"] == pytest.approx(5 / 3)


def test_contour_first_depth(monkeypatch):
    from matplotlib import pyplot as plt
    from matplotlib.axes import Axes
    from digitalmodel.hydrodynamics.parametric_hull_analysis.charts import passing_ship_contour

    grids = []
    original = Axes.contourf

    def capture(self, x, y, z, **kwargs):
        grids.append(z)
        return original(self, x, y, z, **kwargs)

    monkeypatch.setattr(Axes, "contourf", capture)
    values = [passing(h, d, v, 10000 * 30/h + d + v - 62)
              for h in (30, 15) for d in (60, 80) for v in (2, 3)]
    plt.close(passing_ship_contour(values, "ship"))
    assert grids[0][0, 0] == 10000


@pytest.mark.parametrize("omega", [[True], np.ma.array([.7], mask=True)])
def test_original_frequency_validation(omega):
    with pytest.raises(ValueError, match="omega"):
        encounter_frequency(omega, 5, [0])
