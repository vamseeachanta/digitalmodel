"""System mass of the three NREL 5 MW OpenFAST r-test rows (#7307).

The system mass of each row is the sum of the ElastoDyn masses of the
OpenFAST r-test inputs (commit dd5feaaa), recorded with file and line
locators under ``mass_components`` in each row's basis file:

- platform: ``PtfmMass`` (ElastoDyn line 90);
- hub and nacelle: ``HubMass`` and ``NacMass`` (lines 83 and 87), yaw bearing
  ``YawBrMass`` (line 89, zero);
- tower: ``TMassDen`` x ``AdjTwMa`` over ``TowerHt - TowerBsHt`` (ElastoDyn
  lines 65 and 66, tower file lines 14 and 20-30);
- blades: ``NumBl`` x ``BMassDen`` x ``AdjBlMs`` over ``TipRad - HubRad``
  (ElastoDyn lines 45-47, blade file lines 11 and 17-65), shared by the rows
  and recorded in docs/domains/orcaflex/wind/nrel5mw-rotor/blade_mass.yml.

The distributed masses are integrated here by a hand-written trapezoidal sum
of the recorded stations (the exact integral of the piecewise-linear input
table); the test does not import the catalogue code to do it.
"""

import datetime
import math
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.common import validate
from digitalmodel.floating_wind.platform_cases import load_platforms

ROOT = Path(__file__).resolve().parents[2]
CATALOGUE = ROOT / "data" / "floating_wind_platforms"
BLADE = ROOT / "docs" / "domains" / "orcaflex" / "wind" / "nrel5mw-rotor" / "blade_mass.yml"
ROWS = ("nrel5-oc3-hywind", "nrel5-iti-barge", "nrel5-mit-nrel-tlp")


def _trapezoid(fractions, densities, length):
    total = 0.0
    for i in range(1, len(fractions)):
        total += 0.5 * (densities[i] + densities[i - 1]) * (fractions[i] - fractions[i - 1])
    return total * length


def _value(node):
    return node["value"]


@pytest.fixture(scope="module")
def rows():
    return {row["id"]: row for row in load_platforms(CATALOGUE)}


@pytest.fixture(scope="module")
def blade():
    return yaml.safe_load(BLADE.read_text(encoding="utf-8"))


def test_trapezoid_closed_forms():
    # Uniform 100 kg/m over 10 m is 1000 kg; linear 0 to 100 kg/m over 10 m is 500 kg.
    assert _trapezoid([0.0, 0.5, 1.0], [100.0, 100.0, 100.0], 10.0) == pytest.approx(1000.0)
    assert _trapezoid([0.0, 0.3, 1.0], [0.0, 30.0, 100.0], 10.0) == pytest.approx(500.0)


def test_blade_mass_is_the_integral_of_its_stations(blade):
    stations = blade["stations"]
    assert len(stations["bl_fract"]) == 49 == len(stations["bmass_den_kg_m"])
    length = _value(blade["tip_radius"]) - _value(blade["hub_radius"])
    assert length == pytest.approx(61.5)
    mass = _value(blade["adj_bl_ms"]) * _trapezoid(stations["bl_fract"], stations["bmass_den_kg_m"], length)
    assert mass == pytest.approx(17608.83, abs=0.01)
    assert _value(blade["blade_mass"]) == pytest.approx(mass, abs=0.01)


@pytest.mark.parametrize(
    "row_id, tower_kg, system_kg",
    [
        ("nrel5-oc3-hywind", 249718.00, 8065654.49),
        ("nrel5-iti-barge", 347460.23, 6149066.72),
        ("nrel5-mit-nrel-tlp", 347460.23, 9297476.72),
    ],
)
def test_system_mass_is_the_sum_of_the_elastodyn_masses(rows, blade, row_id, tower_kg, system_kg):
    row = rows[row_id]
    basis = yaml.safe_load((ROOT / row["basis_file"]).read_text(encoding="utf-8"))
    parts = basis["mass_components"]
    tower = parts["tower"]
    tower_length = _value(tower["tower_height"]) - _value(tower["tower_base_height"])
    tower_mass = _value(tower["adj_tw_ma"]) * _trapezoid(
        tower["stations"]["ht_fract"], tower["stations"]["tmass_den_kg_m"], tower_length
    )
    assert tower_mass == pytest.approx(tower_kg, abs=0.01)
    assert _value(tower["tower_mass"]) == pytest.approx(tower_mass, abs=0.01)
    assert _value(parts["blade_count"]) == 3
    total = (
        _value(basis["published"]["platform_mass"])
        + tower_mass
        + _value(parts["hub_mass"])
        + _value(parts["nacelle_mass"])
        + _value(parts["yaw_bearing_mass"])
        + _value(parts["blade_count"]) * _value(blade["blade_mass"])
    )
    assert total == pytest.approx(system_kg, abs=0.01)
    assert _value(basis["published"]["system_mass"]) == pytest.approx(total, abs=0.01)
    assert row["system_mass_kg"] == pytest.approx(total, abs=0.01)


@pytest.mark.parametrize(
    "row_id, surplus_kg",
    [
        # rho V - m with WtrDens 1025 kg/m3. This is a sign check only: the
        # surplus is not the vertical mooring pull in general. For the barge
        # the hanging lines pull far more than the surplus (see
        # test_hanging_line_weight_against_the_buoyancy_surplus).
        ("nrel5-oc3-hywind", 164285.76),
        ("nrel5-iti-barge", 933.28),
        ("nrel5-mit-nrel-tlp", 3186613.28),
    ],
)
def test_buoyancy_exceeds_the_system_mass(rows, row_id, surplus_kg):
    row = rows[row_id]
    basis = yaml.safe_load((ROOT / row["basis_file"]).read_text(encoding="utf-8"))
    rho = _value(basis["environment"]["water_density"])
    surplus = rho * row["displacement_m3"] - row["system_mass_kg"]
    assert surplus == pytest.approx(surplus_kg, abs=0.02)
    assert surplus > 0


def _hanging_weight_lower_bound(line_count, mass_in_air, diameter, rho, depth, fairlead_z):
    """Least total vertical pull (kg) of mooring lines anchored on a flat seabed.

    Each line is anchored on the seabed at ``-depth`` and cannot pass below it,
    so its slope at the anchor end is not negative and the vertical pull at the
    fairlead is at least its wet weight over the vertical drop
    ``depth + fairlead_z``: line_count x (mass_in_air - rho pi d^2 / 4) x drop.
    Elastic stretch shortens the unstretched suspended length by T/EA, which
    is below 0.3 % for the three rows here.

    Accepted domain: line_count a positive whole number; mass_in_air (kg/m),
    rho (kg/m^3) and depth (m) finite and positive; diameter (m) finite and
    non-negative, with a positive wet mass; fairlead_z (m) finite in
    [-depth, 0]. Every input is a real scalar (Python or NumPy); booleans,
    masked values, NaN, None, timedelta, datetime, complex and text are
    refused by digitalmodel.common.validate.
    """
    count = validate.positive("line_count", line_count)
    if not count.is_integer():
        raise ValueError(f"line_count must be a whole number, got {line_count!r}")
    mass = validate.positive("mass_in_air", mass_in_air)
    diam = validate.non_negative("diameter", diameter)
    density = validate.positive("rho", rho)
    water = validate.positive("depth", depth)
    z = validate.in_range("fairlead_z", fairlead_z, -water, 0.0)
    wet = validate.positive("wet mass per length", mass - density * math.pi * diam * diam / 4.0)
    return count * wet * (water + z)


def test_hanging_weight_lower_bound_closed_form():
    # 8 lines, 130.403 kg/m in air, 0.0809 m, 1025 kg/m3, 150 m depth, fairlead at -4 m:
    # 1025 x pi/4 x 0.0809^2 = 5.26879 kg/m, wet 125.13421 kg/m, x 146 m x 8 = 146156.76 kg.
    assert _hanging_weight_lower_bound(8, 130.403, 0.0809, 1025.0, 150.0, -4.0) == pytest.approx(146156.76, abs=0.01)
    # No buoyancy, fairlead at the surface: 2 x 10 kg/m x 100 m.
    assert _hanging_weight_lower_bound(np.int64(2), np.float32(10.0), 0, 1025, 100, 0) == pytest.approx(2000.0)
    # Fairlead on the seabed: no drop, no pull.
    assert _hanging_weight_lower_bound(3, 10.0, 0.0, 1025.0, 100.0, -100.0) == 0.0


@pytest.mark.parametrize("position", range(6))
@pytest.mark.parametrize(
    "bad",
    [
        True,
        np.bool_(True),
        np.ma.masked,
        float("nan"),
        None,
        np.timedelta64(8),
        datetime.timedelta(days=1),
        datetime.datetime(2026, 12, 25),
        1 + 0j,
        "8",
        "8 kg",
    ],
)
def test_hanging_weight_lower_bound_refuses_non_real_inputs(position, bad):
    args = [8, 130.403, 0.0809, 1025.0, 150.0, -4.0]
    args[position] = bad
    with pytest.raises((TypeError, ValueError)):
        _hanging_weight_lower_bound(*args)


@pytest.mark.parametrize(
    "args",
    [
        (0, 130.403, 0.0809, 1025.0, 150.0, -4.0),  # no lines
        (7.5, 130.403, 0.0809, 1025.0, 150.0, -4.0),  # fractional count
        (8, -1.0, 0.0809, 1025.0, 150.0, -4.0),  # negative mass
        (8, 130.403, -0.0809, 1025.0, 150.0, -4.0),  # negative diameter
        (8, 130.403, 0.0809, 0.0, 150.0, -4.0),  # no water
        (8, 130.403, 0.0809, 1025.0, 0.0, 0.0),  # no depth
        (8, 130.403, 0.0809, 1025.0, 150.0, 1.0),  # fairlead above the surface
        (8, 130.403, 0.0809, 1025.0, 150.0, -151.0),  # fairlead below the seabed
        (8, 5.0, 0.0809, 1025.0, 150.0, -4.0),  # line floats: wet mass negative
        (8, math.inf, 0.0809, 1025.0, 150.0, -4.0),
    ],
)
def test_hanging_weight_lower_bound_refuses_values_outside_its_domain(args):
    with pytest.raises(ValueError):
        _hanging_weight_lower_bound(*args)


@pytest.mark.parametrize(
    "row_id, lower_bound_kg, balanced",
    [
        # OC3: 3 x (77.7066 - 6.52077) kg/m x 250 m; TLP: 8 x (116.027 - 12.98438) kg/m x 152.11 m;
        # barge: 8 x (130.403 - 5.26879) kg/m x 146 m.
        ("nrel5-oc3-hywind", 53389.37, True),
        ("nrel5-mit-nrel-tlp", 125390.50, True),
        ("nrel5-iti-barge", 146156.76, False),
    ],
)
def test_hanging_line_weight_against_the_buoyancy_surplus(rows, row_id, lower_bound_kg, balanced):
    """A balanced row needs rho V - m at least the hanging line weight; the barge fails it.

    The r-test barge sits out of vertical balance at PtfmVol0, so its
    SOURCES.md must record the gap as not established.
    """
    row = rows[row_id]
    basis_path = ROOT / row["basis_file"]
    basis = yaml.safe_load(basis_path.read_text(encoding="utf-8"))
    mooring = basis["mooring"]
    environment = basis["environment"]
    bound = _hanging_weight_lower_bound(
        _value(mooring["line_count"]),
        _value(mooring["mass_per_length"]),
        _value(mooring["volume_equivalent_diameter"]),
        _value(environment["water_density"]),
        _value(environment["water_depth"]),
        _value(mooring["fairlead"])[2],
    )
    assert bound == pytest.approx(lower_bound_kg, abs=0.01)
    surplus = _value(environment["water_density"]) * row["displacement_m3"] - row["system_mass_kg"]
    assert (surplus >= bound) is balanced
    if not balanced:
        sources = (basis_path.parent / "SOURCES.md").read_text(encoding="utf-8")
        gaps = sources.split("## Not established", 1)[1]
        assert "not in vertical balance at `PtfmVol0`" in gaps
