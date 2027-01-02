# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Arch buoy hydrodynamics, tethers and bridles of the A02 umbilical rows (#7296).

Comparator: every value is re-read here from the public Orcina A02 Steep S and
A02 Pliant S model files held in this repository (OrcaFlex SI units: m, te, kN;
1 te = 1000 kg, 1 kN = 1000 N). Hand values: the tether chain's submerged mass
54.75 - 1025 pi/4 0.0945^2 = 47.561 kg/m and the arch's net buoyancy
1025 x 147 - 99 000 = 51 675 kg.
"""

import datetime
import json
import math
import shutil
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.data_systems.engineering_databases import CatalogueValidationError
from digitalmodel.parametrics.case_spec import validate_case_spec
from digitalmodel.subsea.umbilicals import umbilical_catalogue as uc

ROOT = Path(__file__).resolve().parents[3]
DIRECTORY = ROOT / "data/umbilicals"
EXAMPLES = ROOT / "docs/domains/orcaflex/examples/modular"
TE, KN = 1000.0, 1000.0
CONN = ("Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionAzimuth, "
        "ConnectionDeclination, ConnectionGamma, ConnectionReleaseStage, ConnectionzRelativeTo")
SECTIONS = "LineType, Length, TargetSegmentLength"
ROWS = {
    "a02-umb-upper": "A02/A02 Steep S",
    "a02-umb-lower": "A02/A02 Steep S",
    "a02-pliant-s-umb-upper": "A02/A02 Pliant S",
    "a02-pliant-s-umb-lower": "A02/A02 Pliant S",
}


def _model(folder, part):
    return yaml.safe_load((EXAMPLES / folder / "includes" / part).read_text(encoding="utf-8"))


def _named(items, name):
    (item,) = [x for x in items if x["Name"] == name]
    return item


@pytest.fixture(scope="module")
def catalogue():
    return uc.load_umbilicals(DIRECTORY)


@pytest.mark.parametrize("row_id", sorted(ROWS))
def test_arch_hydrodynamics_match_the_model(catalogue, row_id):
    buoy = _named(_model(ROWS[row_id], "08_buoys.yml")["6DBuoys"], "Arch")
    hyd = catalogue["configurations"][row_id]["arch_buoy"]["hydrodynamics"]
    assert hyd["height_m"] == buoy["Height"]
    assert hyd["centre_of_mass_m"] == buoy["CentreOfMass"]
    assert hyd["centre_of_volume_m"] == buoy["CentreOfVolume"]
    assert hyd["moments_of_inertia_kg_m2"] == [v * TE for v in buoy["MomentsOfInertia"]]
    assert hyd["drag_area_m2"] == buoy["DragArea"]
    assert hyd["drag_force_coefficient"] == buoy["DragForceCoefficient"]
    assert hyd["drag_area_moment_m5"] == buoy["DragAreaMoment"]
    assert hyd["drag_moment_coefficient"] == buoy["DragMomentCoefficient"]
    assert hyd["added_mass_coefficient"] == buoy["AddedMassCoefficient"]
    assert hyd["hydrodynamic_inertia_kg_m2"] == [v * TE for v in buoy["HydrodynamicInertia"]]
    assert hyd["added_inertia_coefficient"] == buoy["AddedInertiaCoefficient"]
    # Damping, slam and seabed contact (OrcaFlex SI kN/(m/s) and kN.m/(rad/s) to N).
    assert hyd["unit_damping_force_n_s_m"] == [v * KN for v in buoy["UnitDampingForce"]]
    assert hyd["unit_damping_moment_n_m_s_rad"] == [v * KN for v in buoy["UnitDampingMoment"]]
    assert hyd["slam_area_m2"] == buoy["LumpedBuoySlamArea"]
    assert hyd["slam_force_data_entry"] == buoy["LumpedBuoySlamForceDataEntry"]
    assert hyd["slam_force_data_exit"] == buoy["LumpedBuoySlamForceDataExit"]
    assert hyd["seabed_friction_coefficient"] == buoy["SeabedFrictionCoefficient"]
    # Reference frame of the unit damping ("Fluid" in both A02 examples).
    assert hyd["damping_relative_to"] == buoy["DampingRelativeTo"]
    # Blank (~) in both A02 examples: held as null, the OrcaFlex value.
    assert hyd["hydrodynamic_mass_kg"] == buoy["HydrodynamicMass"] == [None] * 3
    assert (hyd["fluid_acceleration_force_coefficient"]
            == buoy["FluidAccelerationForceCoefficient"] == [None] * 3)
    assert hyd["total_contact_area_m2"] is buoy["TotalContactArea"] is None
    # Applied loads, one zero row each in both examples (kN and kN.m to N).
    for field, key in (("global_applied_loads", "GlobalAppliedLoads"),
                       ("local_applied_loads", "LocalAppliedLoads")):
        assert hyd[field] == [{"origin_m": row["Origin"],
                               "force_n": [v * KN for v in row["Force"]],
                               "moment_n_m": [v * KN for v in row["Moment"]]}
                              for row in buoy[key]], field


@pytest.mark.parametrize("row_id", sorted(ROWS))
def test_tethers_and_bridles_match_the_model(catalogue, row_id):
    lines = _model(ROWS[row_id], "07_lines.yml")["Lines"]
    arch = catalogue["configurations"][row_id]["arch_buoy"]
    names = [t["line"] for t in arch["tethers"]] + [b["line"] for b in arch["bridles"]]
    assert sorted(names) == sorted(x["Name"] for x in lines if x["Name"].startswith(("Tether", "Bridle")))
    for tether in arch["tethers"]:
        line = _named(lines, tether["line"])
        (section,) = line[SECTIONS]
        end_a, end_b = line[CONN]
        assert (end_a[0], end_b[0]) == ("Free", "Anchored")
        assert tether["length_m"] == section[1]
        assert tether["end_a_position_m"] == end_a[1:4]
        assert tether["anchor_position_m"] == end_b[1:4]
    for bridle in arch["bridles"]:
        line = _named(lines, bridle["line"])
        (section,) = line[SECTIONS]
        end_a, end_b = line[CONN]
        assert end_a[0] == "Arch"
        assert bridle["position_on_buoy_m"] == pytest.approx(end_a[1:4], abs=1e-12)
        assert bridle["tether"] == end_b[0]
        assert end_b[1:4] == [0, 0, 0]
        assert bridle["length_m"] == section[1]


@pytest.mark.parametrize("row_id", sorted(ROWS))
def test_tether_line_type_matches_the_model(catalogue, row_id):
    arch = catalogue["configurations"][row_id]["arch_buoy"]
    lt = arch["tether_line_type"]
    chain = _named(_model(ROWS[row_id], "05_line_types.yml")["LineTypes"], lt["source_line_type"])
    assert lt["outer_diameter_m"] == chain["OD"]
    assert lt["mass_per_length_kg_m"] == pytest.approx(chain["MassPerUnitLength"] * TE, rel=1e-12)
    assert lt["axial_stiffness_n"] == pytest.approx(float(chain["EA"]) * KN, rel=1e-12)
    assert (lt["normal_drag_coefficient"], lt["axial_drag_coefficient"]) == (chain["Cd"][0], chain["Cd"][2])
    assert (lt["normal_added_mass_coefficient"], lt["axial_added_mass_coefficient"]) == (
        chain["Ca"][0], chain["Ca"][2])
    assert lt["normal_drag_diameter_m"] == chain["NormalDragLiftDiameter"]
    assert lt["axial_drag_diameter_m"] == pytest.approx(chain["AxialDragLiftDiameter"], rel=1e-15)
    for line in arch["tethers"] + arch["bridles"]:
        (section,) = _named(_model(ROWS[row_id], "07_lines.yml")["Lines"], line["line"])[SECTIONS]
        assert section[0] == lt["source_line_type"]


def test_spot_values_steep_s(catalogue):
    # A02 Steep S: 2" chain OD 0.0945 m, 0.05475 te/m, EA 252.5e3 kN; tethers 32 m,
    # bridles 7.38 m at (+-4, +-3, -5.4) m on the arch.
    arch = catalogue["configurations"]["a02-umb-upper"]["arch_buoy"]
    assert arch["tether_line_type"]["mass_per_length_kg_m"] == pytest.approx(54.75, rel=1e-12)
    assert arch["tether_line_type"]["axial_stiffness_n"] == pytest.approx(252.5e6, rel=1e-12)
    assert [t["length_m"] for t in arch["tethers"]] == [32.0, 32.0]
    assert [b["length_m"] for b in arch["bridles"]] == [7.38] * 4
    assert sorted((round(b["position_on_buoy_m"][0]), b["position_on_buoy_m"][1]) for b in arch["bridles"]) == [
        (-4, -3), (-4, 3), (4, -3), (4, 3)]
    assert arch["hydrodynamics"]["drag_area_m2"] == [26, 13, 62]


@pytest.mark.parametrize("row_id", sorted(ROWS))
def test_case_spec_arch_note_accounts_for_zero_slam_data(row_id):
    arch = uc.base_case_spec(row_id, DIRECTORY)["structure"]["arch_buoy"]
    hydro = arch["hydrodynamics"]
    assert hydro["slam_area_m2"] == 0
    assert hydro["slam_force_data_entry"] == 0
    assert hydro["slam_force_data_exit"] == 0
    assert "slam" not in arch["note"].lower()
    for gap in ("breaking load", "anchor", "holding capacity", "wave-load"):
        assert gap in arch["note"]


@pytest.mark.parametrize("field", [
    "seawater_density_kg_m3", "volume_m3", "mass_kg", "outer_diameter_m", "mass_per_length_kg_m",
])
def test_arch_buoy_calculation_requires_positive_reals(catalogue, field):
    arch = catalogue["configurations"]["a02-umb-upper"]["arch_buoy"]
    for bad in (0, -1, True, np.bool_(True), np.ma.masked, math.nan, math.inf, None,
                np.timedelta64(1, "ns"), np.datetime64("2026-01-01", "ns"),
                datetime.timedelta(days=1), datetime.datetime(2026, 1, 1),
                1 + 0j, np.complex128(1 + 2j), "1", "bad"):
        row = {**arch, "tether_line_type": dict(arch["tether_line_type"])}
        density = np.int32(1025)
        if field == "seawater_density_kg_m3":
            density = bad
        elif field in row:
            row[field] = bad
        else:
            row["tether_line_type"][field] = bad
        with pytest.raises((TypeError, ValueError), match=field):
            uc._arch_buoy(row, density)


def test_case_spec_carries_arch_moorings_with_hand_values():
    spec = uc.base_case_spec("a02-umb-upper", DIRECTORY)
    validate_case_spec(spec)
    arch = spec["structure"]["arch_buoy"]
    assert arch["net_buoyancy_kg"] == pytest.approx(1025.0 * 147.0 - 99000.0, rel=1e-12)
    displaced = 1025.0 * math.pi / 4.0 * 0.0945**2
    assert arch["tether_line_type"]["submerged_mass_kg_per_m"] == pytest.approx(54.75 - displaced, rel=1e-12)
    assert arch["tether_line_type"]["submerged_mass_kg_per_m"] == pytest.approx(47.561, abs=1e-3)
    assert "tethers and bridles" not in arch["note"]
    assert "not established" in arch["note"]


def test_bridle_naming_an_unknown_tether_is_refused(tmp_path):
    target = tmp_path / "umbilicals"
    shutil.copytree(DIRECTORY, target)
    data = json.loads((target / "data.json").read_text(encoding="utf-8"))
    row = [r for r in data["configurations"] if r["id"] == "a02-umb-upper"][0]
    row["arch_buoy"]["bridles"][0]["tether"] = "Tether N"
    (target / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(CatalogueValidationError):
        uc.load_umbilicals(target)
