"""MIT/NREL TLP: hydrodynamic generator data from the OpenFAST r-test (#7307).

``docs/domains/orcaflex/wind/fowt-mit-nrel-tlp/generator_data.yml`` is written by
``scripts/fowt/extract_wamit_platform_generator_data.py mit_nrel_tlp`` from the
OpenFAST/r-test files at commit dd5feaaa (WAMIT ``tlpmit.hst``, ``tlpmit.1``
and ``tlpmit.3``, named by line 18 (PotFile) of the HydroDyn input of case
5MW_TLP_DLL_WTurb_WavesIrr_WavesMulti), in the layout of the OC3 folder.

Spot values are the numbers printed in the pinned source files. The
comparators use only the generator data and ``math``:

- the HydroDyn strip-theory member is one vertical cylinder, D = 18 m, from
  z = -47.89 m to the still-water line. Its plan area and volume equal the WAMIT
  waterplane stiffness C33 / (rho g) and PtfmVol0 to 1e-3 relative (the panel
  model gives both 5.7e-4 smaller than the circle);
- at the longest WAMIT period (125.664 s, omega = 0.05 rad/s) the heave
  excitation of a vertical cylinder in deep water tends to the Froude-Krylov
  value C33 exp(-k d), with k = omega^2 / g, g = 9.80665 m/s^2 (Gravity, line
  31 of the case .fst) and d the draft; it holds to 1e-3 relative. That bound
  is a long-wave limit of the potential-flow result, not an engineering
  allowable.
"""
from __future__ import annotations

import importlib.util
import math
import os
from pathlib import Path

import pytest
import yaml

ROOT = Path(__file__).resolve().parents[2]
FOLDER = ROOT / "docs" / "domains" / "orcaflex" / "wind" / "fowt-mit-nrel-tlp"
SCRIPT = ROOT / "scripts" / "fowt" / "extract_wamit_platform_generator_data.py"
COMMIT = "dd5feaaaa500ba7283140107806300d551cff0a7"
RAW_ENV = "DIGITALMODEL_MIT_NREL_TLP_RAW"
HEADINGS = [0.0, 30.0, 60.0, 90.0, 120.0, 150.0, 180.0]
G = 9.80665  # m/s^2


@pytest.fixture(scope="module")
def data():
    return yaml.safe_load((FOLDER / "generator_data.yml").read_text(encoding="utf-8"))


def _hydro(data, key):
    return data["hydrodynamics"][key]["value"]


def test_every_value_carries_unit_and_pinned_source(data):
    assert data["reference_commit"] == COMMIT
    assert data["extraction"] == "scripts/fowt/extract_wamit_platform_generator_data.py mit_nrel_tlp"
    for key, entry in data["hydrodynamics"].items():
        assert entry["unit"], key
        assert "OpenFAST/r-test" in entry["source"] and COMMIT in entry["source"], key
        assert "tlp" in entry["source"].lower(), key


def test_spot_values_from_the_pinned_files(data):
    assert _hydro(data, "wamit_length_scale") == 1.0
    assert _hydro(data, "reference_volume") == 12179.6  # HydroDyn PtfmVol0
    hst = _hydro(data, "hydrostatic_stiffness_nondimensional")
    assert hst[2][2] == 254.3254  # tlpmit.hst 3 3
    assert hst[3][3] == hst[4][4] == -286499.1  # tlpmit.hst 4 4 and 5 5
    zero = _hydro(data, "added_mass_zero_frequency_nondimensional")
    infinite = _hydro(data, "added_mass_infinite_frequency_nondimensional")
    assert zero[0][0] == 10783.46 and zero[0][4] == -241706.8  # tlpmit.1 period -1
    assert infinite[2][2] == 1467.749 and infinite[4][4] == 6571000.0  # tlpmit.1 period 0


def test_heading_zero_excitation_spot_values(data):
    table = data["hydrodynamics"]["wave_excitation_by_period_nondimensional"]
    rows = {row[0]: row for row in table["value"]}
    # tlpmit.3, period 125.664 s, heading 0, modes 1, 3 and 5.
    assert rows[125.664][1:] == [26.02353, 89.99891, 251.2438, 0.004753212, 597.6248, -90.00109]


def test_heading_table_covers_0_to_180_in_30_deg_steps(data):
    table = data["hydrodynamics"]["wave_excitation_by_heading_nondimensional"]
    assert [entry["heading_deg"] for entry in table["value"]] == HEADINGS
    zero = table["value"][0]["value"]
    first = data["hydrodynamics"]["wave_excitation_by_period_nondimensional"]["value"]
    for full, short in zip(zero, first):
        assert [full[0], full[1], full[2], full[5], full[6], full[9], full[10]] == short


def _cylinder(data):
    joints = _hydro(data, "member_joints")
    diameter = _hydro(data, "member_property_sets")[0][1]
    draft = -min(j[3] for j in joints)
    return diameter, draft


def test_member_geometry_matches_waterplane_and_volume(data):
    diameter, draft = _cylinder(data)
    assert (diameter, draft) == (18.0, 47.89)
    area = math.pi * diameter ** 2 / 4.0
    c33 = _hydro(data, "hydrostatic_stiffness_nondimensional")[2][2]
    assert c33 == pytest.approx(area, rel=1e-3)
    assert _hydro(data, "reference_volume") == pytest.approx(area * draft, rel=1e-3)


def test_long_wave_heave_excitation_is_froude_krylov(data):
    rows = data["hydrodynamics"]["wave_excitation_by_period_nondimensional"]["value"]
    longest = max(rows, key=lambda row: row[0])
    omega = 2.0 * math.pi / longest[0]
    _, draft = _cylinder(data)
    c33 = _hydro(data, "hydrostatic_stiffness_nondimensional")[2][2]
    expected = c33 * math.exp(-omega ** 2 / G * draft)
    assert longest[3] == pytest.approx(expected, rel=1e-3)


def test_additional_matrices_are_zero(data):
    for key in ("additional_linear_stiffness", "additional_linear_damping",
                "additional_quadratic_damping"):
        assert all(v == 0.0 for row in _hydro(data, key) for v in row), key


@pytest.mark.skipif(not os.environ.get(RAW_ENV), reason=f"{RAW_ENV} not set")
def test_extraction_reproduces_the_committed_file(data):
    spec = importlib.util.spec_from_file_location("extract_wamit_platform", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    assert module.build("mit_nrel_tlp", Path(os.environ[RAW_ENV])) == data
