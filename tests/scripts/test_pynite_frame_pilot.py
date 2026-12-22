"""PyNite pilot parity against the in-house frame examples; skips without PyNite."""

import importlib.util
import sys
from pathlib import Path

import pytest

pytest.importorskip("Pynite", reason="optional PyNiteFEA is not installed")

PILOT = Path(__file__).resolve().parents[2] / "scripts/oss_pilots/pynite_frame_pilot.py"


def _pilot():
    spec = importlib.util.spec_from_file_location("pynite_frame_pilot", PILOT)
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module  # dataclasses resolve their module by name
    spec.loader.exec_module(module)
    return module


def test_pynite_matches_in_house_frames():
    rows, _ = _pilot().compare()
    assert len(rows) == 10
    for row in rows:
        # Residual comes from the finite axial area used to suppress shortening.
        assert row.rel_diff < 1e-4, row


def test_pynite_reproduces_pinned_reference_values():
    pilot = _pilot()
    # Griffel (1970) case 73, as pinned in test_beam_cases.py.
    portal = pilot.pynite_portal()
    assert portal["horizontal thrust"] == pytest.approx(7.2, rel=1e-4)
    assert portal["midspan deflection"] == pytest.approx(0.0234, rel=1e-4)
    assert portal["column sway at z=3"] == pytest.approx(-0.0054, rel=1e-4)
    # Three-moment solution pinned in test_beam_cases.py.
    beam = pilot.pynite_three_span()
    assert beam["support moment M1"] == pytest.approx(-30.736842105)
    assert beam["support moment M2"] == pytest.approx(-8.315789474)
    assert beam["sum of reactions"] == pytest.approx(136)


def test_pynite_mitc4_square_plate_near_navier():
    # Coarse mesh keeps the test fast; finer meshes are printed by the script.
    result = _pilot().pynite_square_plate(8, "Quad")
    assert result["ratio"] == pytest.approx(1.0, abs=0.01)
