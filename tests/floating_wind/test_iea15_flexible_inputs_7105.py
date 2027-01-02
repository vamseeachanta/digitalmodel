"""Input domain of the IEA 15 MW flexible builder (#7105).

Every station value the tube formulas read, the RNA and the platform mass
properties must be finite real numbers in their physical range; before this
check a NaN, negative, zero, infinite or boolean value passed into the spec.
"""
from __future__ import annotations

import copy
from datetime import timedelta

import numpy as np
import pytest

from digitalmodel.floating_wind.iea15_flexible_spec import (
    STEP_SPAN,
    build_flexible_spec,
    rna_about_own_centre,
    tower_moduli,
    tower_sections,
)
from digitalmodel.floating_wind.iea15_orcaflex_spec import load_sources

BAD = [float("nan"), float("inf"), -1.0, 0.0, True, np.bool_(True), None, "1",
       1 + 0j, timedelta(1), np.ma.masked]


@pytest.fixture(scope="module")
def sources():
    return load_sources()


def _with_station(data, column, value, row=5):
    data = copy.deepcopy(data)
    data["floating_tower"]["value"][row][column] = value
    return data


# Columns read by the tube formulas: diameter, thickness (mm), mass per
# length, bending EI, torsion GJ and axial EA.
@pytest.mark.parametrize("column", [1, 2, 3, 6, 8, 9])
@pytest.mark.parametrize("value", BAD, ids=repr)
def test_station_values_refused(sources, column, value):
    _, data = sources
    bad = _with_station(data, column, value)
    for call in (tower_moduli, tower_sections):
        with pytest.raises((ValueError, TypeError)):
            call(bad)


@pytest.mark.parametrize("column", [1, 2, 3, 6, 8, 9])
def test_first_and_last_station_checked(sources, column):
    _, data = sources
    for row in (0, -1):
        with pytest.raises(ValueError):
            tower_sections(_with_station(data, column, float("nan"), row))


def test_numpy_integer_station_values_accepted(sources):
    _, data = sources
    value = data["floating_tower"]["value"][5][1]
    assert value == int(value)
    ours = tower_sections(_with_station(data, 1, np.int32(value)))
    assert ours == tower_sections(data)


def test_wall_thicker_than_radius_refused(sources):
    _, data = sources
    outer = data["floating_tower"]["value"][5][1]
    with pytest.raises(ValueError, match="thickness"):
        tower_moduli(_with_station(data, 2, outer * 1000.0 / 2.0 + 1.0))


def test_poisson_ratio_above_half_refused(sources):
    _, data = sources
    gj = data["floating_tower"]["value"][5][8]
    with pytest.raises(ValueError, match="Poisson"):
        tower_moduli(_with_station(data, 8, gj / 10.0))


def test_descending_elevation_refused(sources):
    _, data = sources
    rows = data["floating_tower"]["value"]
    with pytest.raises(ValueError, match="ascending"):
        tower_sections(_with_station(data, 0, rows[4][0] - 1.0, row=5))


def test_span_of_exactly_step_span_is_a_section(sources):
    """41.01 - 41.0 is 0.00999999999999801 in floats; it is on STEP_SPAN, not a step."""
    _, data = sources
    rows = data["floating_tower"]["value"]
    assert rows[3][0] == 41.0
    moved = _with_station(data, 0, 41.01, row=4)
    assert moved["floating_tower"]["value"][4][0] - 41.0 < STEP_SPAN
    before = [s["length"] for s in tower_sections(data)]
    lengths = [s["length"] for s in tower_sections(moved)]
    # The 41.0 -> 41.01 span becomes a tapered section in four pieces.
    assert len(lengths) == len(before) + 4
    assert sum(lengths[2:6]) == pytest.approx(0.01, rel=1e-6)
    assert sum(lengths) == pytest.approx(sum(before), rel=1e-12)


@pytest.mark.parametrize("key,value", [
    ("rna_mass", float("nan")), ("rna_mass", -5.0), ("rna_mass", 0.0), ("rna_mass", True),
    ("tower_top", float("inf")), ("tower_top", None),
    ("rna_center_of_gravity", [0.0, float("nan"), 150.0]),
    ("rna_center_of_gravity", [0.0, 150.0]),
    ("rna_inertia_cg", [[1.0, 0.0, 0.0], [0.0, True, 0.0], [0.0, 0.0, 1.0]]),
    ("rna_inertia_cg", [[1.0, 0.0], [0.0, 1.0]]),
])
def test_rna_inputs_refused(sources, key, value):
    basis, _ = sources
    basis = copy.deepcopy(basis)
    basis["system"][key]["value"] = value
    with pytest.raises((ValueError, TypeError)):
        rna_about_own_centre(basis)


def test_rna_inertia_below_parallel_axis_term_refused(sources):
    """A tower-top tensor smaller than m r^2 gives a negative moment about the centre."""
    basis, _ = sources
    basis = copy.deepcopy(basis)
    basis["system"]["rna_inertia_cg"]["value"] = np.eye(3).tolist()
    with pytest.raises(ValueError, match="inertia"):
        rna_about_own_centre(basis)


@pytest.mark.parametrize("key,value", [
    ("platform_mass", float("nan")), ("platform_mass", 0.0), ("platform_mass", np.bool_(True)),
    ("platform_center_of_gravity", [0.0, 0.0, float("inf")]),
    ("platform_center_of_gravity", [0.0, 0.0]),
    ("platform_inertia_cg", [[float("nan")] * 3] * 3),
])
def test_platform_inputs_refused(sources, key, value):
    basis, data = sources
    basis = copy.deepcopy(basis)
    basis["system"][key]["value"] = value
    with pytest.raises((ValueError, TypeError)):
        build_flexible_spec(basis, data)


def test_published_sources_still_build(sources):
    spec = build_flexible_spec(*sources)
    assert spec["fowt"]["representation"] == "flexible"
    assert len(spec["fowt"]["tower"]["sections"]) == len(tower_sections(sources[1]))
