# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Check the tree worked example against independently written hand values.

Every expected number below is worked by hand from the synthetic inputs; no
expectation is taken from running the library. Tolerances are round-off only.
"""

import math
import runpy
from pathlib import Path

import pytest

EXAMPLE = Path(__file__).resolve().parents[3] / "examples/subsea/tree_worked_example.py"


@pytest.fixture(scope="module")
def result():
    """Run the example script and return its step results."""
    return runpy.run_path(str(EXAMPLE))["worked_example"]()


def test_catalog_selects_only_the_horizontal_tree_meeting_rwp(result):
    """hxt-b fails 70 MPa < 80 MPa; vxt-a has the wrong orientation."""
    assert result["selected"] == ("hxt-a",)


def test_equal_percentage_trim_at_three_quarter_opening(result):
    """40 * 16**-0.25 = 40 / 2 = 20."""
    assert result["trim_cv"] == pytest.approx(20.0, rel=1e-12)


def test_choking_differential(result):
    """0.9**2 * (1000 - 0.8 * 125) = 0.81 * 900 = 729 psi."""
    assert result["critical_drop_psi"] == pytest.approx(729.0, rel=1e-12)


def test_choke_flow_critical_and_subcritical(result):
    """20*sqrt(729/0.81)=20*30=600 gpm; 20*sqrt(81/0.81)=20*10=200 gpm."""
    choked, sub = result["choked"], result["subcritical"]
    assert choked.regime == "critical"
    assert choked.effective_drop_psi == pytest.approx(729.0, rel=1e-12)
    assert choked.flow_gpm == pytest.approx(600.0, rel=1e-12)
    assert sub.regime == "subcritical"
    assert sub.effective_drop_psi == pytest.approx(81.0, rel=1e-12)
    assert sub.flow_gpm == pytest.approx(200.0, rel=1e-12)


def test_series_valve_loss_at_choked_rate(result):
    """0.81*(600/1200)**2 + 0.81*(600/600)**2 = 0.2025 + 0.81 = 1.0125 psi."""
    assert result["series_drop_psi"] == pytest.approx(1.0125, rel=1e-12)


def test_bore_capacities(result):
    """v = 150/sqrt(900) = 5 m/s; Q = pi*d**2*5/4 for d = 0.1 and 0.05 m."""
    assert result["production"].velocity_m_s == pytest.approx(5.0, rel=1e-12)
    assert result["production"].rate_m3_s == pytest.approx(0.0125 * math.pi, rel=1e-12)
    assert result["annulus"].rate_m3_s == pytest.approx(0.003125 * math.pi, rel=1e-12)


def test_handoff_keeps_ports_separate_and_subtracts_loss(result):
    """0.03 < 0.0393 and 0.005 < 0.0098 m3/s; 10 MPa - 1 MPa = 9 MPa."""
    handoff = result["handoff"]
    assert handoff.production_rate_m3_s == 0.03
    assert handoff.annulus_rate_m3_s == 0.005
    assert handoff.downstream_pressure_pa == pytest.approx(9e6, rel=1e-12)
    assert handoff.within_capacity is True


def test_main_prints_every_step(capsys):
    """The script runs as __main__ and prints one line per step."""
    runpy.run_path(str(EXAMPLE), run_name="__main__")
    lines = capsys.readouterr().out.strip().splitlines()
    assert len(lines) == 9
    assert lines[0] == "selected: ('hxt-a',)"
