"""Offline test of examples/domains/vessel/vessel_streaming_example.py::example_complete_workflow (#4349).

The example used a fixed 20 m draft for whatever type the live vessel mapped to. A drillship
row lists drafts 10, 12 and 14 m; at 20 m its GM is -2.413 m, so the writer refused the roll
placeholder (#4491). The draft is now the row's deepest design draft, max(drafts).
"""

import importlib.util
import socket
import sys
from pathlib import Path

import pytest
import requests
import yaml

from digitalmodel.data_systems.data_procurement import VesselClient


REPO_ROOT = Path(__file__).resolve().parents[3]
EXAMPLE = REPO_ROOT / "examples" / "domains" / "vessel" / "vessel_streaming_example.py"
CONFIG = REPO_ROOT / "tests" / "fixtures" / "data_procurement" / "vessel_example_config.yml"
# A live-API record for a drilling ship, with the generic Drillship row's particulars (no DWT).
DRILLSHIP = {"name": "Test Drillship", "type": "Drilling Ship",
             "length": 230.0, "beam": 42.0, "depth": 25.0, "draft": 0.0}


@pytest.fixture(autouse=True)
def forbid_network(monkeypatch):
    def blocked(*args, **kwargs):
        raise AssertionError("network access attempted")

    monkeypatch.setattr(requests.Session, "request", blocked)
    monkeypatch.setattr(socket, "create_connection", blocked)
    monkeypatch.setattr(socket.socket, "connect", blocked)


@pytest.fixture
def run_example(monkeypatch):
    """Run example_complete_workflow offline; return every summary the writer produced."""
    monkeypatch.setattr(sys, "path", list(sys.path))
    # The example's own config path (examples/domains/specs/...) is absent; use the tracked fixture.
    real_from_config = VesselClient.from_config.__func__
    monkeypatch.setattr(VesselClient, "from_config",
                        classmethod(lambda cls, path: real_from_config(cls, str(CONFIG))))
    summaries = []
    real_writer = VesselClient.to_orcaflex_vessel

    def capture(self, *args, **kwargs):
        text = real_writer(self, *args, **kwargs)
        summaries.append(yaml.safe_load(text))
        return text

    monkeypatch.setattr(VesselClient, "to_orcaflex_vessel", capture)
    spec = importlib.util.spec_from_file_location("vessel_streaming_example_4349", EXAMPLE)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)

    def run(live_vessel):
        def get_vessel(self, identifier, identifier_type="auto"):
            if live_vessel is None:
                raise RuntimeError("live vessel API unavailable (test)")
            return dict(live_vessel)

        monkeypatch.setattr(VesselClient, "get_vessel", get_vessel)
        module.example_complete_workflow()
        return summaries

    return run


def test_drill_type_vessel_gets_a_computed_roll_period(run_example):
    # Drillship at 14 m (hand check): Cb 0.85, Cwp 0.91, KB 7.307692, BM 12.352941, KG 17.3,
    # GM 2.360633 m; roll 2 pi * 0.38 * 42 / sqrt(9.81 * 2.360633) = 20.8384 s.
    summaries = run_example(DRILLSHIP)
    vessel = summaries[-1]["Vessel"]
    assert vessel["Draft"] == 14.0
    assert vessel["GM"] == pytest.approx(2.360633484162893, rel=1e-9)
    assert vessel["NaturalRollPeriod"] == pytest.approx(20.838380805365915, rel=1e-9)


def test_vlcc_fallback_at_its_deepest_design_draft(run_example):
    # Live API unavailable: the generic VLCC at max(drafts) = 22 m (hand check: Cb 0.817737,
    # Cwp 0.877737, KB 11.501289, BM 15.582539, KG 24.4, GM 2.683827 m;
    # roll 2 pi * 0.38 * 58 / sqrt(9.81 * 2.683827) = 26.9886 s; heave 2 pi sqrt(22 / 4.905) = 13.3067 s).
    summaries = run_example(None)
    vessel = summaries[-1]["Vessel"]
    assert vessel["Draft"] == 22.0
    assert vessel["GM"] == pytest.approx(2.683827478018692, rel=1e-9)
    assert vessel["NaturalRollPeriod"] == pytest.approx(26.988556541119845, rel=1e-9)
    assert vessel["NaturalHeavePeriod"] == pytest.approx(13.306740968701808, rel=1e-9)
