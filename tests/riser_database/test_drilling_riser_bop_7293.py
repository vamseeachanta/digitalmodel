"""BOP stack record from the public OrcaFlex example B06 "Running BOP" (#7293).

Comparator: every number is read back here from the converted example held in
``docs/domains/orcaflex/examples/modular/B06/`` (``08_buoys.yml``, 6D buoy
``BOP``; ``03_environment.yml``) without the module's field table, and the
displaced volume is recomputed by hand from the listed cylinders.
"""

import json
import math
import shutil
from pathlib import Path

import pytest
import yaml

from digitalmodel.data_systems.engineering_databases import CatalogueValidationError
from digitalmodel.riser_database import drilling_riser_stackups as stackups

ROOT = Path(__file__).resolve().parents[2]
DIRECTORY = ROOT / "data/drilling_riser_stackups"
B06 = ROOT / "docs/domains/orcaflex/examples/modular/B06/B06 Running BOP/includes"
TE = 1000.0


def _buoy():
    buoys = yaml.safe_load((B06 / "08_buoys.yml").read_text(encoding="utf-8"))["6DBuoys"]
    (bop,) = [b for b in buoys if b["Name"] == "BOP"]
    return bop


def test_b06_bop_record_is_the_source_buoy():
    source = _buoy()
    bop = stackups.bop_stack("orcina-b06-running-bop")
    assert source["Mass"] == 180  # te, OrcaFlex SI units
    assert bop["mass_kg"] == 180.0 * TE
    assert bop["moments_of_inertia_kg_m2"] == [v * TE for v in source["MomentsOfInertia"]]
    assert bop["moments_of_inertia_kg_m2"] == [1545e3, 1545e3, 90e3]
    assert bop["centre_of_mass_above_stack_base_m"] == source["CentreOfMass"][2] == 4.5
    assert [[c["outer_diameter_m"], c["inner_diameter_m"], c["length_m"]]
            for c in bop["cylinders"]] == [
        [c["CylinderOuterDiameter"], c["CylinderInnerDiameter"], c["CylinderLength"]]
        for c in source["Cylinders"]]
    assert len(bop["cylinders"]) == 10
    assert bop["citation"]["catalogue_number"] == "B06"


def test_b06_bop_seawater_density_is_the_source_environment():
    env = yaml.safe_load((B06 / "03_environment.yml").read_text(encoding="utf-8"))["Environment"]
    bop = stackups.bop_stack("orcina-b06-running-bop")
    assert bop["seawater_density_kg_m3"] == env["Density"] * TE == 1025.0


def test_b06_bop_apparent_mass_by_hand():
    # Cylinder diameters 1, 1, 1, 2, 2.5, 1, 2, 2.5, 2, 3 m, each 1 m long, solid:
    # V = pi/4 * (1+1+1+4+6.25+1+4+6.25+4+9) = pi/4 * 37.5 m^3.
    volume = math.pi / 4.0 * 37.5
    check = stackups.bop_apparent_mass(stackups.bop_stack("orcina-b06-running-bop"))
    assert check["displaced_volume_m3"] == pytest.approx(volume, rel=1e-12)
    assert check["height_m"] == pytest.approx(10.0, rel=1e-12)
    assert check["apparent_mass_kg"] == pytest.approx(180e3 - 1025.0 * volume, rel=1e-12)
    assert check["apparent_mass_kg"] == pytest.approx(149_811.26, rel=1e-6)


def test_b01_gap_still_names_the_missing_lmrp_and_bop_of_the_b01_stack():
    row = stackups.stackup_row("orcina-b01-drilling-riser")
    assert row["gaps"]["lmrp_bop"].startswith("not established")


def test_loader_refuses_a_bop_with_an_unresolved_citation(tmp_path):
    copy = tmp_path / "catalogue"
    shutil.copytree(DIRECTORY, copy)
    data = json.loads((copy / "data.json").read_text(encoding="utf-8"))
    data["bop_stacks"][0]["citation_id"] = "missing"
    (copy / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(CatalogueValidationError):
        stackups.load_bop_stacks(copy)


def test_unknown_bop_is_refused():
    with pytest.raises(ValueError, match="no BOP stack"):
        stackups.bop_stack("missing")


def test_loader_refuses_a_cylinder_bore_not_below_its_diameter(tmp_path):
    copy = tmp_path / "catalogue"
    shutil.copytree(DIRECTORY, copy)
    data = json.loads((copy / "data.json").read_text(encoding="utf-8"))
    cylinder = data["bop_stacks"][0]["cylinders"][0]
    cylinder["inner_diameter_m"] = cylinder["outer_diameter_m"]
    (copy / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(CatalogueValidationError, match="cylinder inner diameter"):
        stackups.load_bop_stacks(copy)


@pytest.mark.parametrize("cylinders", [[], [{"outer_diameter_m": 1,
                                           "inner_diameter_m": 0, "length_m": 0}]])
def test_bop_displacement_requires_geometry(cylinders):
    stack = stackups.bop_stack("orcina-b06-running-bop")
    stack["cylinders"] = cylinders
    with pytest.raises(ValueError):
        stackups.bop_apparent_mass(stack)
