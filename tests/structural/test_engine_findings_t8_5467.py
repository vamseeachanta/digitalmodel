"""Hand-worked checks of the Table 8 corrections (PRO-139, #5467)."""

import math

import pytest

from digitalmodel.structural.parachute import deployment_checks as dc


def test_fillet_throat_is_leg_over_root_two():
    # 0.120 in leg / sqrt(2) = 0.0848528137... in (was 0.707 x 0.120 = 0.08484 in).
    assert dc.Hardware().weld_throat_in == pytest.approx(0.08485281374238571, rel=1e-15)


def test_gasket_loads_use_pi(monkeypatch):
    # b0 = 0.375 > 0.25: b = 0.5 sqrt(0.375) = 0.30618622 in, G = 17.75 - 2b = 17.13762756 in.
    # H = pi/4 G^2 P, Hp = 2 b pi G m P, Wm2 = pi b G y, P = 100 psi, m = 3, y = 10000 psi.
    from pathlib import Path

    from digitalmodel.structural.flange_analysis.calculations import analyze
    from tests.structural.test_duplicate_engines_strength_geotech_motion_heat import _flange_case

    monkeypatch.setenv("LLM_WIKI_PATH", str(Path(__file__).resolve().parents[2]))
    loads = analyze(_flange_case(0.375, 17.75, 3.0, 10000.0, 100.0))["bolt_loads"]
    b = 0.5 * math.sqrt(0.375)
    g = 17.75 - 2 * b
    assert loads["H"] == pytest.approx(23067.00886, rel=1e-9)
    assert loads["H"] == pytest.approx(math.pi / 4 * g**2 * 100.0, rel=1e-15)
    assert loads["Wm2"] == pytest.approx(math.pi * b * g * 10000.0, rel=1e-15)
    assert loads["Wm2"] == pytest.approx(164848.95991, rel=1e-10)
