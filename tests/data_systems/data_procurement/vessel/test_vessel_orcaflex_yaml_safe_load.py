"""Regression tests for the numeric fields in exported OrcaFlex vessel YAML."""

import numpy as np
import pytest
import yaml

from digitalmodel.data_systems.data_procurement.vessel.api_clients import (
    GenericRAOClient,
)
from digitalmodel.data_systems.data_procurement.vessel.client import VesselClient


@pytest.fixture
def vessel():
    """Use the generic VLCC example from vessel/api_clients/generic_rao_client.py."""
    example = GenericRAOClient.VESSEL_TYPES["VLCC"]
    return {
        "length": example["loa"],
        "beam": example["beam"],
        "depth": example["depth"],
        "draft": example["drafts"][1],
        "dwt": example["dwt"],
    }


@pytest.mark.parametrize(
    "draft_type", [float, np.float64], ids=["python-draft", "numpy-draft"]
)
def test_orcaflex_vessel_yaml_is_safe_loadable_with_plain_numbers(vessel, draft_type):
    client = VesselClient({"apis": {"GenericRAO": {}}})
    draft = draft_type(vessel["draft"])
    raos = client.get_vessel_raos(
        vessel_type="VLCC", draft=draft, wave_directions=[45], frequencies=np.array([0.5])
    )

    text = client.to_orcaflex_vessel(vessel, raos, draft=draft)
    data = yaml.safe_load(text)
    assert "!!python" not in text
    fields = data["Vessel"]
    assert fields["Draft"] == draft
    for key in ("Draft", "NaturalRollPeriod", "NaturalPitchPeriod", "NaturalHeavePeriod"):
        assert type(fields[key]) in (int, float), key
    # At 20.0 m draft, the hand estimate is 2π √(2 × 20 / 9.81) = 12.7 s.
    assert fields["NaturalHeavePeriod"] == pytest.approx(12.7, abs=0.05)
    rows = data["VesselRAOs"]["RAOData"]
    assert rows
    for row in rows:
        for key in ("WaveDirection", "Frequency", "Amplitude", "Phase"):
            assert type(row[key]) in (int, float), key
        assert (row["WaveDirection"], row["Frequency"]) == (45, 0.5)


def test_explicit_draft_sets_heave_period_written_with_it(vessel):
    client = VesselClient({"apis": {"GenericRAO": {}}})
    assert vessel["draft"] == 20.0
    fields = yaml.safe_load(client.to_orcaflex_vessel(vessel, draft=15.0))["Vessel"]
    assert fields["Draft"] == 15.0
    # Heave estimate at the exported 15.0 m draft: 2π √(2 × 15 / 9.81) = 10.988 s.
    assert fields["NaturalHeavePeriod"] == pytest.approx(10.988, abs=0.001)


def test_numpy_particulars_and_supplied_hydrostatics_round_trip(vessel):
    client = VesselClient({"apis": {"GenericRAO": {}}})
    vessel = {key: np.float64(value) for key, value in vessel.items()}
    hydro = client.calculate_hydrostatics(vessel)
    raos = client.get_vessel_raos(vessel_type="VLCC", draft=vessel["draft"])
    # The exporter can use the supplied hydrostatics without the original deadweight.
    particulars = {key: vessel[key] for key in ("length", "beam", "draft")}
    data = yaml.safe_load(client.to_orcaflex_vessel(particulars, raos, hydro))
    assert data["VesselRAOs"]["RAOData"]
    fields = data["Vessel"]

    expected = {
        "Length": vessel["length"],
        "Breadth": vessel["beam"],
        "Xcg": vessel["length"] / 2,
        "Draft": vessel["draft"],
        "Displacement": hydro["displacement"],
        "Zcg": hydro["kg_center_gravity"],
        "GM": hydro["gm_metacentric_height"],
        "RadiusOfGyrationAboutX": hydro["radii_of_gyration"]["roll"],
        "RadiusOfGyrationAboutY": hydro["radii_of_gyration"]["pitch"],
        "RadiusOfGyrationAboutZ": hydro["radii_of_gyration"]["yaw"],
    }
    for key, value in expected.items():
        assert type(fields[key]) in (int, float), key
        assert fields[key] == value, key
