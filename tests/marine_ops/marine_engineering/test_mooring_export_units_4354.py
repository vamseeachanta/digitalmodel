"""Every mooring line-type fragment exports in one unit set: m, te, s, kN (#4354).

OrcaFlex's SI units system takes mass per unit length in te/m and forces in kN
(the #4339 native-SI convention). The rope fragment moved to kN first; the chain
and wire fragments still wrote newtons, and all three wrote kg/m, so one
taut-leg model mixed kN with N and read mass 1,000 times high.

Literals are hand-derived from each client's internal coefficients, not from
the code under test (masses rounded to 0.01 kg/m as the clients store them):

Chain R4, 120 mm (grade factor 50 kN/mm^2, d^2 = 14,400 mm^2):
  proof   = 2 x 14,400 x 50 / 1000            = 1,440.0 kN
  MBL     = 3 x 14,400 x 50 / 1000            = 2,160.0 kN
  mass    = 7.86 x 14,400 / 1000              = 113.184, stored 113.18 kg/m = 0.11318 te/m
  sub     = 113.184 x (1 - 1.025/7.85)        = 98.405, stored 98.41 kg/m  = 0.09841 te/m
  EA      = pi/4 x 14,400 x 0.25 x 200        = 565,486.7, stored 565,487 kN
Wire 6x36 IWRC, 100 mm (d^2 = 10,000 mm^2):
  MBL     = 0.72 x 10,000                     = 7,200.0 kN
  mass    = 4.0 x 10,000 / 1000               = 40.00 kg/m = 0.04 te/m
  sub     = 40.0 x (1 - 1.025/7.85)           = 34.777, stored 34.78 kg/m = 0.03478 te/m
  EA      = pi/4 x 10,000 x 0.55 x 100        = 431,969.0, stored 431,969 kN
Polyester rope, 220 mm:
  mass    = 1380 x pi/4 x 0.22^2 x 0.8        = 41.967, stored 41.97 kg/m = 0.04197 te/m
  sub     = 41.967 x (1 - 1.025/1.38)         = 10.796, stored 10.80 kg/m = 0.0108 te/m
"""

from __future__ import annotations

import pytest
import yaml

from digitalmodel.data_systems.data_procurement.mooring.client import MooringClient
from digitalmodel.data_systems.data_procurement.mooring.database_clients.chain_db_client import (
    ChainDatabaseClient,
)
from digitalmodel.data_systems.data_procurement.mooring.database_clients.synthetic_rope_db_client import (
    SyntheticRopeDatabaseClient,
)
from digitalmodel.data_systems.data_procurement.mooring.database_clients.wire_rope_db_client import (
    WireRopeDatabaseClient,
)


def _load(text: str) -> dict:
    return yaml.safe_load(text)["LineType"]


def test_chain_r4_120mm_fragment_in_te_and_kn():
    client = ChainDatabaseClient()
    line = _load(client.to_orcaflex_line_type(client.get_chain("R4", 120)))
    # #5426: MBL = 0.0274 x 120^2 x (44 - 0.08 x 120) = 13572.864 kN (R4 coefficient of
    # mooring_router CHAIN_DATABASE); proof load 0.0216 x 120^2 x 34.4 = 10699.776 kN
    # (DNV-OS-E302 2008 Table C1, R4 stud link; was 2/3 of MBL, 9048.576); EA = 85.4 x 120^2 kN;
    # mass 0.0219 x 120^2 kg/m = 0.31536 te/m, submerged x (1 - 1.025/7.85).
    # Before, 3 d^2 x 50 gave an MBL of 2160 kN.
    assert line["Proof load"] == pytest.approx(10699.776, abs=1e-9)
    assert line["Minimum breaking load"] == pytest.approx(13572.864, abs=1e-9)
    assert line["EA"] == pytest.approx(1229760.0, abs=1e-9)
    assert line["Mass per unit length"] == pytest.approx(0.31536, abs=1e-12)
    assert line["Submerged mass per unit length"] == pytest.approx(0.27418, abs=1e-12)


def test_wire_6x36_iwrc_100mm_fragment_in_te_and_kn():
    client = WireRopeDatabaseClient()
    line = _load(client.to_orcaflex_line_type(client.get_wire_rope("6x36 IWRC", 100)))
    assert line["Minimum breaking load"] == pytest.approx(7200.0, abs=1e-9)
    assert line["EA"] == pytest.approx(431969.0, abs=1e-9)
    assert line["Mass per unit length"] == pytest.approx(0.04, abs=1e-12)
    assert line["Submerged mass per unit length"] == pytest.approx(0.03478, abs=1e-12)


def test_polyester_220mm_fragment_mass_in_te_per_m():
    client = SyntheticRopeDatabaseClient()
    line = _load(client.to_orcaflex_line_type(client.get_synthetic_rope("polyester", 220)))
    assert line["Mass per unit length"] == pytest.approx(0.04197, abs=1e-12)
    assert line["Submerged mass per unit length"] == pytest.approx(0.0108, abs=1e-12)


def test_taut_leg_export_uses_one_unit_set_throughout():
    client = MooringClient()
    design = client.design_mooring_line(
        design_load=2000, water_depth=1500, mooring_type="taut_leg"
    )
    kinds = [segment["type"] for segment in design["segments"]]
    assert "synthetic_rope" in kinds and "chain" in kinds

    text = client.to_orcaflex_mooring(design)
    document = yaml.safe_load(text)
    line_types = document["LineTypes"]
    assert len(line_types) == len(design["segments"])
    assert [line["Name"] for line in line_types] == [
        segment["LineType"] for segment in document["Line"]["Segments"]
    ]

    for segment, line in zip(design["segments"], line_types):
        component = segment["component"]
        # Same unit set for every segment: kN forces and te/m masses, equal
        # to the catalogue's kN and kg/m values with no factor of 1,000.
        assert line["Minimum breaking load"] == pytest.approx(
            component["minimum_breaking_load"], rel=1e-12
        ), segment["type"]
        assert line["Mass per unit length"] == pytest.approx(
            component["mass_per_meter"] / 1000, abs=1e-9
        ), segment["type"]
        # Independent magnitude check: a mooring line of 130 mm or less
        # weighs under 1 te/m and breaks below 100,000 kN, so a value in
        # newtons or kg/m falls outside these bounds.
        assert 0.0 < line["Mass per unit length"] < 1.0, segment["type"]
        assert 100.0 < line["Minimum breaking load"] < 1.0e5, segment["type"]


def test_export_rejects_unknown_segment_type():
    client = MooringClient()
    design = client.design_mooring_line(
        design_load=2000, water_depth=1500, mooring_type="taut_leg"
    )
    design["segments"][1]["type"] = "unknown"
    with pytest.raises(ValueError, match="segment type"):
        client.to_orcaflex_mooring(design)
