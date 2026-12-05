"""OrcaFlex vessel YAML from VesselClient parses with ``yaml.safe_load``.

Natural periods and RAO grid values are computed with numpy; the emitted
YAML must hold plain numbers, not python/object tags.
"""

import yaml

from digitalmodel.data_systems.data_procurement.vessel.client import VesselClient


def _plain_scalar(value):
    return type(value) in (int, float, str)


def test_orcaflex_vessel_yaml_is_safe_loadable_with_plain_numbers():
    client = VesselClient({"apis": {"GenericRAO": {}}})
    vessel = {
        "name": "Test VLCC",
        "length": 330.0,
        "beam": 60.0,
        "depth": 30.0,
        "draft": 20.0,
        "dwt": 300000.0,
    }
    raos = client.get_vessel_raos(vessel_type="VLCC", draft=20.0)
    hydro = client.calculate_hydrostatics(vessel, draft=20.0)

    text = client.to_orcaflex_vessel(vessel, raos, hydro, draft=20.0)

    assert "!!python" not in text
    data = yaml.safe_load(text)
    for key in ("NaturalRollPeriod", "NaturalPitchPeriod", "NaturalHeavePeriod"):
        assert _plain_scalar(data["Vessel"][key]), key
    rows = data["VesselRAOs"]["RAOData"]
    assert rows
    for row in rows:
        assert _plain_scalar(row["WaveDirection"])
        assert _plain_scalar(row["Frequency"])
