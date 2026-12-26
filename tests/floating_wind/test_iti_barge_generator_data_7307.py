"""ITI Energy barge: hydrodynamic generator data from the OpenFAST r-test (#7307).

``docs/domains/orcaflex/wind/fowt-iti-barge/generator_data.yml`` is written by
``scripts/fowt/extract_wamit_platform_generator_data.py iti_barge`` from the OpenFAST/r-test
files at commit dd5feaaa (WAMIT ``Barge.hst``, ``Barge.1`` and ``Barge.3``;
HydroDyn input of case 5MW_ITIBarge_DLL_WTurb_WavesIrr), in the layout of the
OC3 folder.

Spot values are the numbers printed in the pinned source files. The
comparators use only the generator data and ``math``:

- the HydroDyn strip-theory member is one cylinder whose plan area equals the
  WAMIT waterplane stiffness C33 / (rho g) = 1600 m^2 to 5e-6 relative (the
  diameter is printed to 1e-4 m, which resolves the area to 2.2e-6);
- the barge is symmetric about both horizontal axes, so surge and sway
  entries agree to 1e-4 relative (the infinite-frequency A11 and A22 differ by
  1.1e-5 relative, a panel-mesh effect);
- at the longest WAMIT period (125.664 s) the heave excitation tends to the
  hydrostatic stiffness C33; it holds to 1e-2 relative. That bound is a
  long-wave limit of the potential-flow result, not an engineering allowable.
"""
from __future__ import annotations

import importlib.util
import math
import os
from pathlib import Path

import pytest
import yaml

ROOT = Path(__file__).resolve().parents[2]
FOLDER = ROOT / "docs" / "domains" / "orcaflex" / "wind" / "fowt-iti-barge"
SCRIPT = ROOT / "scripts" / "fowt" / "extract_wamit_platform_generator_data.py"
COMMIT = "dd5feaaaa500ba7283140107806300d551cff0a7"
RAW_ENV = "DIGITALMODEL_ITI_BARGE_RAW"
HEADINGS = [0.0, 30.0, 60.0, 90.0, 120.0, 150.0, 180.0]


@pytest.fixture(scope="module")
def data():
    return yaml.safe_load((FOLDER / "generator_data.yml").read_text(encoding="utf-8"))


def _hydro(data, key):
    return data["hydrodynamics"][key]["value"]


def test_every_value_carries_unit_and_pinned_source(data):
    assert data["reference_commit"] == COMMIT
    assert data["extraction"] == "scripts/fowt/extract_wamit_platform_generator_data.py iti_barge"
    for key, entry in data["hydrodynamics"].items():
        assert entry["unit"], key
        assert "OpenFAST/r-test" in entry["source"] and COMMIT in entry["source"], key


def test_spot_values_from_the_pinned_files(data):
    assert _hydro(data, "wamit_length_scale") == 1.0
    assert _hydro(data, "reference_volume") == 6000.0  # HydroDyn PtfmVol0
    hst = _hydro(data, "hydrostatic_stiffness_nondimensional")
    assert hst[2][2] == 1600.0  # Barge.hst 3 3
    assert hst[3][3] == hst[4][4] == 201300.0  # Barge.hst 4 4 and 5 5
    zero = _hydro(data, "added_mass_zero_frequency_nondimensional")
    infinite = _hydro(data, "added_mass_infinite_frequency_nondimensional")
    assert zero[0][0] == 1776.617 and zero[0][4] == 12977.80  # Barge.1 period -1
    assert zero[2][2] == 28804.41 and zero[5][5] == 243439.4
    assert infinite[0][0] == 730.8306 and infinite[2][2] == 18175.98  # Barge.1 period 0
    assert infinite[4][4] == 1229520.0


def test_radiation_rows_by_period(data):
    table = data["hydrodynamics"]["radiation_by_period_nondimensional"]
    assert table["columns"][:2] == ["period s", "A11"]
    periods = [row[0] for row in table["value"]]
    assert periods == sorted(periods) and len(periods) == 100
    assert all(p > 0 for p in periods)


def test_heading_zero_excitation_spot_values(data):
    table = data["hydrodynamics"]["wave_excitation_by_period_nondimensional"]
    assert table["heading_deg"] == 0.0
    rows = {row[0]: row for row in table["value"]}
    # Barge.3, period 125.664 s, heading 0, modes 1, 3 and 5.
    assert rows[125.664][1:] == [1.983066, 90.0, 1591.02, 0.002962686, 54.47115, 90.0]


def test_heading_table_covers_0_to_180_in_30_deg_steps(data):
    table = data["hydrodynamics"]["wave_excitation_by_heading_nondimensional"]
    assert [entry["heading_deg"] for entry in table["value"]] == HEADINGS
    assert len(table["columns"]) == 13
    zero = table["value"][0]["value"]
    first = data["hydrodynamics"]["wave_excitation_by_period_nondimensional"]["value"]
    for full, short in zip(zero, first):
        assert [full[0], full[1], full[2], full[5], full[6], full[9], full[10]] == short


def test_member_plan_area_equals_waterplane_stiffness(data):
    props = _hydro(data, "member_property_sets")
    joints = _hydro(data, "member_joints")
    assert len(props) == 1 and len(joints) == 2
    diameter = props[0][1]
    assert diameter == 45.1352
    area = math.pi * diameter ** 2 / 4.0
    c33 = _hydro(data, "hydrostatic_stiffness_nondimensional")[2][2]
    assert area == pytest.approx(c33, rel=5e-6)
    assert [j[3] for j in joints] == [-4.0, 0.0]  # z of the two joints, m


def test_double_symmetry_of_added_mass(data):
    for key in ("added_mass_zero_frequency_nondimensional",
                "added_mass_infinite_frequency_nondimensional"):
        a = _hydro(data, key)
        assert a[1][1] == pytest.approx(a[0][0], rel=1e-4), key
        assert a[3][3] == pytest.approx(a[4][4], rel=1e-4), key


def test_heading_90_sway_equals_heading_0_surge(data):
    by_heading = data["hydrodynamics"]["wave_excitation_by_heading_nondimensional"]["value"]
    zero, ninety = by_heading[0]["value"], by_heading[3]["value"]
    for a, b in zip(zero, ninety):
        assert b[3] == pytest.approx(a[1], rel=1e-4, abs=1e-6)  # |X2|(90) vs |X1|(0)


def test_long_wave_heave_excitation_tends_to_c33(data):
    rows = data["hydrodynamics"]["wave_excitation_by_period_nondimensional"]["value"]
    longest = max(rows, key=lambda row: row[0])
    c33 = _hydro(data, "hydrostatic_stiffness_nondimensional")[2][2]
    assert longest[3] == pytest.approx(c33, rel=1e-2)


def test_additional_matrices_are_zero(data):
    for key in ("additional_linear_stiffness", "additional_linear_damping",
                "additional_quadratic_damping"):
        assert all(v == 0.0 for row in _hydro(data, key) for v in row), key


@pytest.mark.skipif(not os.environ.get(RAW_ENV), reason=f"{RAW_ENV} not set")
def test_extraction_reproduces_the_committed_file(data):
    spec = importlib.util.spec_from_file_location("extract_wamit_platform", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    assert module.build("iti_barge", Path(os.environ[RAW_ENV])) == data
