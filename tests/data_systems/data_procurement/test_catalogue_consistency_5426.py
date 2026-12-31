"""Catalogue rows follow from their dimensions and the formulas held in this repository (#5426)."""

import math
import warnings
from pathlib import Path

import pytest
import yaml

from digitalmodel.data_systems.data_procurement.mooring.database_clients.chain_db_client import (
    CHAIN_MBL_COEFFICIENTS, ChainDatabaseClient, chain_mbl_kn,
)
from digitalmodel.data_systems.data_procurement.mooring.database_clients.connector_db_client import (
    ConnectorDatabaseClient,
)
from digitalmodel.data_systems.data_procurement.mooring.database_clients.wire_rope_db_client import (
    WireRopeDatabaseClient,
)
from digitalmodel.data_systems.data_procurement.riser.database_clients.pipe_db_client import (
    PipeSpecificationClient,
)
from digitalmodel.materials.line_pipe import NPS_OD_IN, SCHEDULE_WT_IN
from digitalmodel.solvers.orcaflex.modular_generator.routers.mooring_router import CHAIN_DATABASE

ROOT = Path(__file__).resolve().parents[3]


def test_pipe_catalogue_uses_the_b36_10m_outside_diameter_and_wall():
    """NPS 2 uses the actual OD and the catalogue's canonical X52 yield strength."""
    client = PipeSpecificationClient()
    pipe = client.get_pipe(2, "SCH 40", "X52") if hasattr(client, "get_pipe") else next(
        p for p in client.pipe_database
        if (p["nominal_diameter"], p["schedule"], p["grade"]) == (2, "SCH 40", "X52"))
    assert pipe["outer_diameter_in"] == NPS_OD_IN[2.0] == 2.375
    burst = 2 * pipe["yield_strength_mpa"] * pipe["wall_thickness_in"] / pipe["outer_diameter_in"]
    assert pipe["burst_pressure_mpa"] == pytest.approx(burst, rel=1e-9)
    limit = 2 * 360 * 0.154 / 2.375
    assert pipe["burst_pressure_mpa"] == pytest.approx(limit, rel=1e-9)
    for demand, expected in ((limit, True), (limit * 1.000001, False)):
        found = client.find_by_pressure_rating(demand, diameter=2, safety_factor=1.0)
        assert (pipe in found) == expected
    for p in client.pipe_database:
        nps = float(p["nominal_diameter"])
        assert p["outer_diameter_in"] == NPS_OD_IN[nps]
        tabulated = SCHEDULE_WT_IN.get(nps, {}).get(p["schedule"])
        assert p["confirmed"] == (tabulated is not None)
        if tabulated is not None:
            assert p["wall_thickness_in"] == tabulated


def test_pipe_selection_warns_for_a_wall_without_a_source():
    with pytest.warns(UserWarning, match="not confirmed"):
        PipeSpecificationClient().find_by_pressure_rating(1.0, diameter=30, safety_factor=1.0)


def test_chain_mbl_follows_the_grade_formula():
    """76 mm R3: 0.0223 x 76^2 x (44 - 0.08 x 76) = 4884 kN; before, 762.4 kN."""
    assert chain_mbl_kn("R3", 76) == pytest.approx(4884.3, abs=0.05)
    for grade, coefficient in CHAIN_MBL_COEFFICIENTS.items():
        assert CHAIN_DATABASE[grade]["mbl_coeff"] == coefficient
    chain = ChainDatabaseClient().get_chain("R3", 76)
    assert chain["minimum_breaking_load"] == pytest.approx(chain_mbl_kn("R3", 76))
    assert chain["confirmed"] is True


def test_chain_grade_without_a_coefficient_is_not_offered():
    client = ChainDatabaseClient()
    assert all(c["minimum_breaking_load"] is None and c["confirmed"] is False
               for c in client.chain_database if c["grade"] == "R6")
    with pytest.warns(UserWarning, match="R6"):
        found = client.find_by_design_load(1000.0, safety_factor=1.0)
    assert found and all(c["grade"] != "R6" for c in found)


def test_connector_for_chain_is_sized_to_the_chain_mbl():
    """R4 76 mm: MBL 0.0274 x 76^2 x 37.92 = 6001 kN, so every connector offered has WLL >= 3000 kN."""
    with warnings.catch_warnings():
        warnings.simplefilter("ignore", UserWarning)
        found = ConnectorDatabaseClient().find_for_chain(chain_grade="R4", chain_diameter=76)
    required = chain_mbl_kn("R4", 76) / 2
    assert required == pytest.approx(3000.6, abs=0.5)
    assert all(c["working_load_limit"] >= required for c in found)


def test_rope_strengths_without_a_source_warn_on_selection():
    rope = WireRopeDatabaseClient().get_wire_rope(construction="6x36 IWRC", diameter=64)
    assert rope["confirmed"] is False
    with pytest.warns(UserWarning, match="not confirmed"):
        WireRopeDatabaseClient().find_by_design_load(100.0, construction="6x36 IWRC", safety_factor=1.0)


def test_synthetic_profile_submerged_weight_follows_mass_and_density():
    doc = yaml.safe_load((ROOT / "src/digitalmodel/orcaflex/data/synthetic_rope_profiles.yml")
                         .read_text(encoding="utf-8"))
    density = {"polyester": 1380.0, "hmpe": 970.0, "nylon": 1140.0, "aramid": 1440.0}
    for name, profile in doc["profiles"].items():
        expected = profile["mass_per_unit_length_kg_m"] * 9.80665 * (1 - 1025.0 / density[profile["material"]])
        assert profile["submerged_weight_n_m"] == pytest.approx(expected, abs=0.05), name


def test_aqwa_vicinay_51mm_follows_the_orq_formula():
    import csv
    rows = list(csv.DictReader((ROOT / "src/digitalmodel/data/marine_engineering/aqwa/chain.csv")
                               .read_text(encoding="utf-8").splitlines()))
    for row in rows:
        if row["series"].startswith("vicinay"):
            d = float(row["diameter_mm"])
            assert float(row["mbl_kN"]) == pytest.approx(0.0211 * d ** 2 * (44 - 0.08 * d), abs=0.5), row


def test_catenary_selection_takes_a_chain_a_catalogue_connector_can_serve():
    from digitalmodel.data_systems.data_procurement.mooring import MooringClient

    client = MooringClient()
    with warnings.catch_warnings():
        warnings.simplefilter("ignore", UserWarning)
        line = client.design_mooring_line(3100, 200, soil_type="sand", safety_factor=2.0)
    chain = line["segments"][0]["component"]
    connector = line["connectors"][0]
    # The smallest chain by MBL (R5 73 mm) needs WLL above the 3200 kN catalogue
    # maximum; the selection moves on to a chain a connector can serve.
    assert connector["working_load_limit"] >= chain["minimum_breaking_load"] / 2
    assert chain["minimum_breaking_load"] / 2.0 >= 3100


def test_validator_reports_a_strength_that_is_not_established():
    from digitalmodel.data_systems.data_procurement.mooring import MooringClient

    client = MooringClient()
    r6 = ChainDatabaseClient().get_chain("R6", 76)
    assert r6["minimum_breaking_load"] is None
    line = {
        "mooring_type": "catenary",
        "water_depth": 100.0,
        "total_length": 150.0,
        "design_load": 1000.0,
        "segments": [{"type": "chain", "component": r6, "length": 100, "name": "Upper Chain"}],
    }
    result = client.validate_design(line, safety_factor=1.67)
    assert result["valid"] is False
    assert any("not established" in issue for issue in result["issues"])
