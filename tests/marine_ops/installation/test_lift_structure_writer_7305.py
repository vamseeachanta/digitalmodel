"""Modular-generator writer for neutral lift-structure cases (#7305).

The writer turns a neutral lowering case into a ``ProjectInputSpec`` with the
structure hung from an all-fixed constraint at its lowering depth. These tests generate the OrcaFlex
include files without a licence and check the written values against the
catalogue row and the source example's own environment file.
"""

from __future__ import annotations

import copy
import datetime as dt
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.marine_ops.installation.lift_structure_cases import (
    DATABASE_DIR,
    expand_cases,
    load_lift_structures,
)
from digitalmodel.marine_ops.installation.lift_structure_writer import to_modular_spec
from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec

ROOT = Path(__file__).resolve().parents[3]


@pytest.fixture(scope="module")
def rows():
    return {row["id"]: row for row in load_lift_structures(DATABASE_DIR)}


def _case(row, sea_state, depth=20.0):
    return expand_cases([row], sea_states=[sea_state], lowering_depths_m=[depth])[0]


def _includes(spec, tmp_path):
    ModularModelGenerator.from_spec(ProjectInputSpec(**spec)).generate(tmp_path)
    merged = {}
    for path in sorted((tmp_path / "includes").glob("*.yml")):
        merged.update(yaml.safe_load(path.read_text(encoding="utf-8")) or {})
    return merged


def _source_env(row):
    path = ROOT / row["source_dir"] / "includes" / "03_environment.yml"
    return yaml.safe_load(path.read_text(encoding="utf-8"))["Environment"]


def test_cone_buoy_is_written_from_the_row_and_held_at_depth(rows, tmp_path):
    row = rows["orcina-f01-lowered-cone"]
    spec = to_modular_spec(_case(row, {"name": "source"}, depth=20.0))
    model = _includes(spec, tmp_path)
    buoy = next(b for b in model["6DBuoys"] if b["Name"] == row["buoy_name"])
    assert buoy["BuoyType"] == "Lumped buoy"
    # A Fixed buoy has no parent and reports no connection load; the buoy
    # hangs from an all-fixed constraint whose in-frame is at z = -20 m.
    assert buoy["Connection"] == f"{row['buoy_name']} holder"
    assert buoy["InitialPosition"] == [0.0, 0.0, 0.0]
    holder = next(c for c in model["Constraints"] if c["Name"] == buoy["Connection"])
    assert holder["InFrameConnection"] == "Fixed"
    assert holder["ConstraintType"] == "Calculated DOFs"
    assert holder["InFrameInitialPosition"] == [0.0, 0.0, -20.0]
    assert holder["InFrameInitialAttitude"] == [0.0, 0.0, 0.0]
    assert holder["DOFFree, DOFInitialValue"] == [[False]] * 6
    assert buoy["Mass"] == pytest.approx(300.0)  # te, row 300 000 kg
    assert buoy["MomentsOfInertia"] == pytest.approx([4125.0, 4125.0, 2250.0])
    assert buoy["Volume"] == pytest.approx(281.762)
    assert buoy["Height"] == pytest.approx(10.0)
    assert buoy["CentreOfVolume"] == pytest.approx([0.0, 0.0, 2.567])
    assert buoy["DragArea"] == pytest.approx([52.5, 52.5, 78.54])
    assert buoy["DragForceCoefficient"] == pytest.approx([0.85, 0.85, 1.12])
    assert buoy["AddedMassCoefficient"] == pytest.approx([0.6, 0.6, 1.183031542])


def test_environment_uses_the_row_and_the_source_seabed(rows, tmp_path):
    row = rows["orcina-f01-lowered-cone"]
    spec = to_modular_spec(_case(row, {"name": "source"}))
    env = _includes(spec, tmp_path)["Environment"]
    source = _source_env(row)
    assert env["SeabedOriginDepth"] == pytest.approx(100.0)
    assert env["WaterSurfaceZ"] == 0  # buoy z = -depth is below the mean water level
    assert env["Density"] == pytest.approx(1.025)
    assert env["SeabedNormalStiffness"] == pytest.approx(source["SeabedNormalStiffness"])
    assert env["SeabedShearStiffness"] == pytest.approx(source["SeabedShearStiffness"])
    train = env["WaveTrains"][0]
    assert train["WaveType"] == "Dean stream"
    assert train["WaveHeight"] == pytest.approx(0.0)
    assert train["WavePeriod"] == pytest.approx(10.0)
    assert train["WaveDirection"] == pytest.approx(180.0)


def test_source_jonswap_keeps_tz_and_gamma_one(rows, tmp_path):
    row = rows["orcina-f01-trapped-water-pile"]
    spec = to_modular_spec(_case(row, {"name": "source"}, depth=10.0))
    env = _includes(spec, tmp_path)["Environment"]
    train = env["WaveTrains"][0]
    assert train["WaveType"] == "JONSWAP"
    assert train["WaveHs"] == pytest.approx(1.0)
    assert train["WaveTz"] == pytest.approx(8.0)
    assert "WaveTp" not in train
    assert train["WaveGamma"] == pytest.approx(1.0)
    assert env["RefCurrentSpeed"] == pytest.approx(1.0)
    assert env["RefCurrentDirection"] == pytest.approx(90.0)


def test_parametric_jonswap_needs_a_caller_gamma(rows, tmp_path):
    row = rows["orcina-f01-trapped-water-pile"]
    case = _case(row, {"name": "hs2", "type": "jonswap", "hs_m": 2.0, "tp_s": 9.0})
    with pytest.raises(ValueError, match="gamma"):
        to_modular_spec(case)
    spec = to_modular_spec(case, jonswap_gamma=2.0, gamma_source="parametric input")
    train = _includes(spec, tmp_path)["Environment"]["WaveTrains"][0]
    assert train["WaveHs"] == pytest.approx(2.0)
    assert train["WaveTp"] == pytest.approx(9.0)
    assert train["WaveGamma"] == pytest.approx(2.0)


def test_spar_row_is_refused_while_added_mass_is_not_established(rows):
    case = _case(rows["orcina-f07-suction-anchor"], {"name": "source"})
    with pytest.raises(ValueError, match="added mass"):
        to_modular_spec(case)


def test_written_spec_records_what_is_not_carried(rows):
    spec = to_modular_spec(_case(rows["orcina-f01-lowered-cone"], {"name": "source"}))
    notes = spec["metadata"]["description"]
    assert "held fixed" in notes and "connection force" in notes
    assert "slam" in notes and "rigging" in notes


def test_row_gaps_reach_the_written_description(rows):
    spec = to_modular_spec(_case(rows["orcina-f01-trapped-water-pile"], {"name": "source"}))
    assert "trapped-water mass inside the pile" in spec["metadata"]["description"]


# Seabed contact: the lumped-buoy height is spread equally about the centre
# of volume, so the bottom is at -depth + z_CoV - height / 2.
# Cone: -d + 2.567 - 5 >= -100 gives d <= 97.567 m.
# Pile: CoV at the origin, height 3 m: -d - 1.5 >= -100 gives d <= 98.5 m.
@pytest.mark.parametrize("row_id, contact_depth, too_deep", [
    ("orcina-f01-lowered-cone", 97.567, 97.568),
    ("orcina-f01-trapped-water-pile", 98.5, 98.501),
])
def test_depth_is_refused_once_the_buoy_reaches_the_seabed(rows, row_id, contact_depth,
                                                           too_deep):
    row = rows[row_id]
    spec = to_modular_spec(_case(row, {"name": "source"}, depth=contact_depth))
    assert spec["generic"]["constraints"][0]["in_frame_initial_position"][2] == -contact_depth
    for depth in (too_deep, 100.0):
        with pytest.raises(ValueError, match="seabed"):
            to_modular_spec(_case(row, {"name": "source"}, depth=depth))


def _set(case, path, value):
    *head, last = path
    target = case
    for key in head:
        target = target[key]
    if value is _DELETE:
        del target[last]
    else:
        target[last] = value


_DELETE = object()
_BAD_SCALARS = [float("nan"), float("inf"), None, True, np.True_, "2", np.timedelta64(1),
                dt.timedelta(seconds=1), dt.datetime(2026, 1, 1), 1 + 0j, np.ma.masked]
_SCALAR_PATHS = {
    ("load_case", "depth_m"): [-1.0, 150.0],
    ("materials", "mass_kg"): [0.0, -1.0],
    ("materials", "displaced_volume_m3"): [0.0],
    ("geometry", "height_m"): [0.0, -1.0],
    ("environment", "water_depth_m"): [0.0, -100.0],
    ("environment", "water_density_kg_m3"): [0.0],
    ("environment", "current", "speed_m_s"): [-1.0],
    ("environment", "current", "direction_deg"): [],
    ("environment", "sea_state", "hs_m"): [0.0, -1.0],
    ("environment", "sea_state", "tz_s"): [0.0],
    ("environment", "sea_state", "direction_deg"): [],
    ("environment", "sea_state", "gamma"): [0.5, 7.5],
}
_BAD_LISTS = [[], [1.0], [1.0, 1.0, 1.0, 1.0], [float("nan"), 1.0, 1.0],
              [1.0, 1.0, float("nan")], [1.0, True, 1.0], [1.0, None, 1.0], ["1", "1", "1"],
              [1.0, np.timedelta64(1), 1.0], [1 + 1j, 1.0, 1.0],
              np.ma.array([1.0, 1.0, 1.0], mask=[0, 1, 0]), None, "1, 1, 1"]
_LIST_PATHS = [
    ("materials", "moments_of_inertia_kg_m2"), ("geometry", "initial_attitude_deg"),
    ("geometry", "centre_of_mass_m"), ("geometry", "centre_of_volume_m"),
    ("hydrodynamics", "drag_area_m2"), ("hydrodynamics", "drag_coefficient"),
    ("hydrodynamics", "added_mass_coefficient"),
]
_NEGATIVE_LIST_PATHS = [
    ("materials", "moments_of_inertia_kg_m2"), ("hydrodynamics", "drag_area_m2"),
    ("hydrodynamics", "drag_coefficient"), ("hydrodynamics", "added_mass_coefficient"),
]
_BAD_CASES = (
    [(path, value) for path, extra in _SCALAR_PATHS.items()
     for value in [*_BAD_SCALARS, *extra]]
    + [(path, value) for path in _LIST_PATHS for value in _BAD_LISTS]
    + [(path, [-1.0, 1.0, 1.0]) for path in _NEGATIVE_LIST_PATHS]
)


@pytest.mark.parametrize("path, value", _BAD_CASES,
                         ids=[f"{'.'.join(p)}={v!r}"[:60] for p, v in _BAD_CASES])
def test_values_outside_the_domain_are_refused(rows, path, value):
    # The pile's source sea state is JONSWAP (Hs 1, Tz 8, gamma 1), so every
    # wave field is written; the cone's is a Dean stream.
    case = copy.deepcopy(_case(rows["orcina-f01-trapped-water-pile"], {"name": "source"}))
    _set(case, path, value)
    with pytest.raises((ValueError, TypeError)):
        to_modular_spec(case)


@pytest.mark.parametrize("path", [*_SCALAR_PATHS, *_LIST_PATHS])
def test_a_missing_field_is_refused(rows, path):
    case = copy.deepcopy(_case(rows["orcina-f01-trapped-water-pile"], {"name": "source"}))
    _set(case, path, _DELETE)
    # A missing gamma or period is reported as not established (ValueError).
    with pytest.raises((KeyError, ValueError)):
        to_modular_spec(case)


@pytest.mark.parametrize("path, value", [
    (("environment", "sea_state", "height_m"), float("nan")),
    (("environment", "sea_state", "height_m"), -1.0),
    (("environment", "sea_state", "period_s"), 0.0),
    (("environment", "sea_state", "direction_deg"), None),
])
def test_dean_stream_values_outside_the_domain_are_refused(rows, path, value):
    case = copy.deepcopy(_case(rows["orcina-f01-lowered-cone"], {"name": "source"}))
    _set(case, path, value)
    with pytest.raises((ValueError, TypeError)):
        to_modular_spec(case)


def test_numpy_integers_are_accepted_and_written_as_floats(rows, tmp_path):
    case = copy.deepcopy(_case(rows["orcina-f01-lowered-cone"], {"name": "source"}))
    case["load_case"]["depth_m"] = np.int64(20)
    case["materials"]["mass_kg"] = np.int32(300000)
    case["environment"]["water_depth_m"] = np.uint16(100)
    case["geometry"]["height_m"] = np.int64(10)
    case["materials"]["moments_of_inertia_kg_m2"] = np.array([4125000, 4125000, 2250000])
    spec = to_modular_spec(case)
    yaml.safe_dump(spec)  # a NumPy scalar left in the spec would not dump
    model = _includes(spec, tmp_path)
    buoy = model["6DBuoys"][0]
    assert buoy["Mass"] == 300.0 and type(buoy["Mass"]) is float
    assert buoy["MomentsOfInertia"] == [4125.0, 4125.0, 2250.0]
    assert model["Constraints"][0]["InFrameInitialPosition"] == [0.0, 0.0, -20.0]


@pytest.mark.parametrize("gamma", [20.0, 1e308, 7.0000001, 0.9999999, float("nan"), True])
def test_caller_gamma_above_seven_or_below_one_is_refused(rows, gamma):
    case = _case(rows["orcina-f01-trapped-water-pile"],
                 {"name": "hs2", "type": "jonswap", "hs_m": 2.0, "tp_s": 9.0})
    with pytest.raises((ValueError, TypeError)):
        to_modular_spec(case, jonswap_gamma=gamma, gamma_source="parametric input")


@pytest.mark.parametrize("gamma", [1.0, 7.0])
def test_caller_gamma_limits_are_accepted(rows, gamma):
    case = _case(rows["orcina-f01-trapped-water-pile"],
                 {"name": "hs2", "type": "jonswap", "hs_m": 2.0, "tp_s": 9.0})
    spec = to_modular_spec(case, jonswap_gamma=gamma, gamma_source="parametric input")
    assert spec["environment"]["raw_properties"]["WaveTrains"][0]["WaveGamma"] == gamma


def test_unused_or_unsourced_caller_gamma_is_refused(rows):
    parametric = _case(rows["orcina-f01-trapped-water-pile"],
                       {"name": "hs2", "type": "jonswap", "hs_m": 2.0, "tp_s": 9.0})
    with pytest.raises(ValueError, match="gamma_source"):
        to_modular_spec(parametric, jonswap_gamma=2.0, gamma_source="")
    for row_id in ("orcina-f01-trapped-water-pile", "orcina-f01-lowered-cone"):
        source = _case(rows[row_id], {"name": "source"})
        with pytest.raises(ValueError, match="gamma"):
            to_modular_spec(source, jonswap_gamma=2.0)


def test_jonswap_with_both_periods_is_refused(rows):
    case = copy.deepcopy(_case(rows["orcina-f01-trapped-water-pile"], {"name": "source"}))
    case["environment"]["sea_state"]["tp_s"] = 9.0
    with pytest.raises(ValueError, match="exactly one"):
        to_modular_spec(case)
