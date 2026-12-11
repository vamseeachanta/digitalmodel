"""Draft-consistent displacement for the vessel client (#4349, after #4467).

DWT/0.85 is the displacement at the design (DWT) draft only. Cb is taken there,
and the submerged volume at an operating draft T is Cb L B T. Before this change the
full-load displacement was used at every draft, so Cb exceeded 1 at shallow drafts
(FPSO T 16: Cb 1.107) and Cwp = Cb + 0.06 exceeded 1 on four generic-table rows.

Pinned values come from an independent re-typed calculation (not this package):
  Cb = (DWT / 0.85 / 1.025) / (L B T_design),  V = Cb L B T,  Cwp = min(Cb + 0.06, 1)
  KB = T (5/6 - Cb / (3 Cwp)),  KG = T + 0.3 (D - T),  BM = (L B^3 / 12) / V
  GM = KB + BM - KG,  roll period = 2 pi (0.38 B) / sqrt(9.81 GM)
"""

import socket

import pytest
import requests

from digitalmodel.data_systems.data_procurement import VesselClient
from digitalmodel.data_systems.data_procurement.vessel.api_clients.generic_rao_client import (
    GenericRAOClient,
)
from pathlib import Path


CONFIG = Path(__file__).resolve().parents[2] / "fixtures" / "data_procurement" / "vessel_example_config.yml"


@pytest.fixture(autouse=True)
def forbid_network(monkeypatch):
    def blocked(*args, **kwargs):
        raise AssertionError("network access attempted")

    monkeypatch.setattr(requests.Session, "request", blocked)
    monkeypatch.setattr(socket, "create_connection", blocked)
    monkeypatch.setattr(socket.socket, "connect", blocked)


@pytest.fixture
def client():
    return VesselClient.from_config(str(CONFIG))


def _table_vessel(name):
    row = GenericRAOClient.VESSEL_TYPES[name]
    return {"name": row["name"], "length": row["loa"], "beam": row["beam"], "depth": row["depth"],
            "drafts": list(row["drafts"]), "dwt": row["dwt"]}


# Type, T, Cb, Cwp, displacement (t), KB (m), GM (m), roll period (s).
# The first four were out of range at 37d44c99; Suezmax T 15 is a moved shallow row.
ROWS = [
    ("VLCC", 18, 0.8177373779169205, 0.8777373779169204, 288770.0534759359, 9.410145459288023, 6.855470394473201, 16.886448700907778),
    ("Aframax", 13, 0.7668572655543053, 0.8268572655543054, 105147.0588235294, 6.8144436299119935, 6.159941671870035, 12.900007171764475),
    ("FPSO", 16, 0.8856297713303931, 0.9456297713303932, 235294.1176470588, 8.338398821295355, 5.887212571295358, 16.965546836445665),
    ("FPSO", 18, 0.8856297713303931, 0.9456297713303932, 264705.88235294115, 9.380698673957275, 3.6240886739572744, 21.623366701624395),
    ("Suezmax", 15, 0.7380248094419943, 0.7980248094419944, 147058.82352941178, 7.8759281621955735, 7.519518562195572, 13.343666553441036),
]


@pytest.mark.parametrize(("name", "draft", "cb", "cwp", "disp", "kb", "gm", "roll"), ROWS)
def test_table_rows_use_draft_consistent_displacement(client, name, draft, cb, cwp, disp, kb, gm, roll):
    vessel = _table_vessel(name)
    hydro = client.calculate_hydrostatics(vessel, draft=float(draft))
    assert hydro["block_coefficient"] == pytest.approx(cb, rel=1e-9)
    assert hydro["waterplane_coefficient"] == pytest.approx(cwp, rel=1e-9)
    assert hydro["displacement"] == pytest.approx(disp, rel=1e-9)
    assert hydro["kb_center_buoyancy"] == pytest.approx(kb, rel=1e-9)
    assert hydro["gm_metacentric_height"] == pytest.approx(gm, rel=1e-9)
    periods = client.calculate_natural_periods(vessel, hydro)
    assert periods["roll"] == pytest.approx(roll, rel=1e-9)


@pytest.mark.parametrize("name", list(GenericRAOClient.VESSEL_TYPES))
def test_no_generic_table_row_exceeds_unity(client, name):
    vessel = _table_vessel(name) if "dwt" in GenericRAOClient.VESSEL_TYPES[name] else None
    if vessel is None:
        pytest.skip("no DWT: fallback displacement, out of scope (#4349)")
    for draft in vessel["drafts"]:
        hydro = client.calculate_hydrostatics(vessel, draft=float(draft))
        assert 0 < hydro["block_coefficient"] <= hydro["waterplane_coefficient"] <= 1


def test_without_drafts_the_vessel_draft_is_the_dwt_draft(client):
    # No "drafts" list: the vessel's own draft (20 m) is the DWT draft, so T 18 scales from it.
    vessel = {"length": 330.0, "beam": 58.0, "depth": 30.0, "draft": 20.0, "dwt": 300000}
    cb20 = 300000 / 0.85 / 1.025 / (330.0 * 58.0 * 20.0)
    hydro = client.calculate_hydrostatics(vessel, draft=18.0)
    assert hydro["block_coefficient"] == pytest.approx(cb20, rel=1e-12)
    assert hydro["displacement"] == pytest.approx(cb20 * 330.0 * 58.0 * 18.0 * 1.025, rel=1e-12)


def test_cwp_is_capped_at_one(client):
    # Design Cb 0.97: Cwp = min(1.03, 1) = 1; KB = T (5/6 - 0.97/3).
    dwt = 0.97 * 100.0 * 20.0 * 10.0 * 1.025 * 0.85
    vessel = {"length": 100.0, "beam": 20.0, "depth": 15.0, "draft": 10.0, "dwt": dwt}
    hydro = client.calculate_hydrostatics(vessel, draft=10.0)
    assert hydro["block_coefficient"] == pytest.approx(0.97, rel=1e-12)
    assert hydro["waterplane_coefficient"] == 1.0
    assert hydro["kb_center_buoyancy"] == pytest.approx(10.0 * (5.0 / 6.0 - 0.97 / 3.0), rel=1e-12)


def test_block_coefficient_above_one_raises(client):
    # DWT too large for the box at the design draft: Cb 1.05.
    dwt = 1.05 * 100.0 * 20.0 * 10.0 * 1.025 * 0.85
    vessel = {"name": "Overfull", "length": 100.0, "beam": 20.0, "depth": 15.0, "draft": 10.0, "dwt": dwt}
    with pytest.raises(ValueError, match=r"Overfull.*draft 10\.0.*Cb 1\.0500"):
        client.calculate_hydrostatics(vessel, draft=10.0)


# ENG-01 #4470 P2/P3 (desk rule): drafts list -> max(drafts); otherwise the larger
# of the stored vessel draft (when > 0) and the operating draft. Parsers store a
# missing draft as 0.0, which must not drop DWT.
VLCC_STORED = {"name": "Test VLCC", "length": 330.0, "beam": 58.0, "depth": 30.0, "dwt": 300000}


def test_stored_draft_zero_is_missing(client):
    hydro = client.calculate_hydrostatics(dict(VLCC_STORED, draft=0.0), draft=20.0)
    # Same as the base hand check at T 20: 300000 / 0.85 t and GM 2.999418 m.
    assert hydro["displacement"] == pytest.approx(352941.17647058825, rel=1e-9)
    assert hydro["block_coefficient"] == pytest.approx(0.8995111157086125, rel=1e-9)
    assert hydro["gm_metacentric_height"] == pytest.approx(2.9994175474760176, rel=1e-9)


def test_stored_draft_zero_without_operating_draft_raises_clearly(client):
    # A parser-stored 0.0 draft and no draft= gave ZeroDivisionError in BM (V = Cb L B 0).
    vessel = dict(VLCC_STORED, draft=0.0)
    with pytest.raises(ValueError, match=r"Test VLCC: operating draft 0\.0 m is not positive"):
        client.calculate_hydrostatics(vessel)
    with pytest.raises(ValueError, match=r"operating draft 0\.0 m is not positive"):
        client.to_orcaflex_vessel(vessel)


def test_operating_draft_deeper_than_stored_draft_is_the_design_draft(client):
    hydro = client.calculate_hydrostatics(dict(VLCC_STORED, draft=10.0), draft=20.0)
    assert hydro["block_coefficient"] == pytest.approx(0.8995111157086125, rel=1e-9)
    assert hydro["displacement"] == pytest.approx(352941.17647058825, rel=1e-9)


def test_cb_error_names_the_design_draft(client):
    # Stored draft 10 m is the design draft for an 8 m operating draft; Cb 1.05 there.
    dwt = 1.05 * 100.0 * 20.0 * 10.0 * 1.025 * 0.85
    vessel = {"name": "Overfull", "length": 100.0, "beam": 20.0, "depth": 15.0, "draft": 10.0, "dwt": dwt}
    with pytest.raises(ValueError, match=r"Overfull: design draft 10\.0 m gives Cb 1\.0500"):
        client.calculate_hydrostatics(vessel, draft=8.0)
