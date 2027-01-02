"""Analytical limits for the quasi-static screen."""

from pathlib import Path
from types import SimpleNamespace

import numpy as np
import pytest
import yaml

from digitalmodel.marine_ops.fowt_quasi_static import basis, geometry, mooring, response


@pytest.fixture
def reference():
    path = Path(__file__).resolve().parents[3] / "docs/domains/orcaflex/wind/fowt-volturnus/basis.yml"
    return yaml.safe_load(path.read_text())


def test_grounded_length_cannot_be_negative():
    # Irvine catenary, s = sqrt(z² + 2az) = 1055 m exceeds the available 850 m.
    with pytest.raises(ValueError, match="suspended"):
        mooring.grounded_horizontal_tension(828, 186, 850, 5846)


@pytest.mark.parametrize("bad", [0, -1, True, np.inf])
def test_invalid_breaking_load(monkeypatch, reference, bad):
    monkeypatch.setattr(mooring, "forces", lambda *_: None)
    line = SimpleNamespace(TA=9e6, TB=11e6, fA=[1, 0, 0], LBot=0, reference_index=0)
    system = SimpleNamespace(lineList=[line])
    reference["analysis"]["intact_tension_factor"]["value"] = 1.953125
    reference["mooring"]["minimum_breaking_load"]["value"] = 20e6
    assert mooring.line_results(system, None, reference, False)[0]["utilisation"] == 1.07421875
    reference["mooring"]["minimum_breaking_load"]["value"] = bad
    with pytest.raises((ValueError, TypeError), match="minimum_breaking_load"):
        mooring.line_results(system, None, reference, False)


def test_lower_union_only(reference):
    reference["geometry"]["draft"]["value"] = 5
    assert geometry.analytical_volume(reference) == pytest.approx(14399.31 * 5 / 7, abs=.01)
    reference["geometry"]["draft"]["value"] = 0
    with pytest.raises(ValueError):
        geometry.analytical_volume(reference)


def test_descending_tower(reference):
    table = reference["system"]["tower_table"]
    table["value"] = [[120, 0, 0, 10000, 0], [20, 0, 0, 10000, 0]]
    with pytest.raises(ValueError, match="elevations"):
        basis.aggregate(reference, "at_cg")


def test_integer_wave_amplitude():
    result = response.wave_statistics(np.array([.5, 1]), np.array([16, 16], dtype=np.uint8),
                                      np.ones(2), 10800)
    assert result["rms"] == pytest.approx(np.sqrt(.5 * 16**2))
    assert result["maximum"] == pytest.approx(42.9755, abs=.0001)


def test_descending_added_mass_grid():
    omega = np.array([1, .7, .4, .1])
    added = omega[:, None, None] * np.eye(6)
    stiffness = np.diag([.048, .117, .375, .576, .7, .95])
    with pytest.raises(ValueError, match="increasing"):
        response.natural_periods(omega, added, np.eye(6), stiffness)


def test_exact_modal_root():
    periods = response.natural_periods(np.array([.02, .25, 1]), np.zeros((3, 6, 6)),
                                       np.eye(6), np.diag([.04, .05, .0625, .08, .10, .12]))
    assert periods[2] == pytest.approx(2 * np.pi / np.sqrt(.0625))


def test_tower_columns_checked_before_conversion(reference):
    table = reference["system"]["tower_table"]
    rows = np.array([[20, 0, 0, 10000, 0], [120, 0, 0, 10000, 0]], dtype=np.int32)
    table["value"] = rows
    assert np.isfinite(basis.aggregate(reference, "at_cg")["inertia_swl"]).all()
    for bad in (True, np.bool_(False), np.ma.masked, None, np.nan, np.timedelta64(1, "s"),
                np.datetime64("2020"), 1j, "0"):
        table["value"] = [list(row[:4]) + [bad] for row in rows]
        with pytest.raises(ValueError, match="tower"):
            basis.aggregate(reference, "at_cg")
    table["value"] = rows[:, :4]
    with pytest.raises(ValueError, match="tower"):
        basis.aggregate(reference, "at_cg")
