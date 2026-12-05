"""VesselClient OrcaFlex YAML is plain YAML and the example config loads (#4349)."""

from pathlib import Path

import yaml

from digitalmodel.data_systems.data_procurement.vessel.api_clients import GenericRAOClient
from digitalmodel.data_systems.data_procurement.vessel.client import VesselClient

CONFIG = Path(__file__).parents[3] / "fixtures" / "data_procurement" / "vessel_example_config.yml"


def test_orcaflex_vessel_yaml_loads_with_safe_load():
    client = VesselClient.from_config(str(CONFIG))
    particulars = GenericRAOClient().get_vessel_particulars("VLCC")
    vessel = {
        "name": "Test VLCC",
        "length": particulars["loa"],
        "beam": particulars["beam"],
        "depth": particulars["depth"],
        "draft": 20.0,
        "dwt": particulars["dwt"],
    }
    raos = client.get_vessel_raos(vessel_type="VLCC", draft=20.0)
    hydro = client.calculate_hydrostatics(vessel, draft=20.0)
    periods = client.calculate_natural_periods(vessel, hydro)

    text = client.to_orcaflex_vessel(vessel, raos, hydro, draft=20.0)

    assert "!!python" not in text
    data = yaml.safe_load(text)
    body = data["Vessel"]
    for key, motion in (
        ("NaturalRollPeriod", "roll"),
        ("NaturalPitchPeriod", "pitch"),
        ("NaturalHeavePeriod", "heave"),
    ):
        assert type(body[key]) is float
        assert body[key] == float(periods[motion])
    rows = data["VesselRAOs"]["RAOData"]
    assert rows
    assert all(type(r["WaveDirection"]) is float for r in rows)
    assert all(type(r["Frequency"]) is float for r in rows)
