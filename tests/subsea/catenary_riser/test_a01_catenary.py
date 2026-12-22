"""Public A01 catenary riser: deck extraction and an independent static check (#3957)."""

import math
import shutil
from pathlib import Path

import pytest
from scipy.integrate import quad

from digitalmodel.subsea.catenary_riser.a01_catenary import (
    G,
    a01_inputs,
    render,
    solve,
)

ROOT = Path(__file__).resolve().parents[3]
MODEL = ROOT / "docs/domains/orcaflex/examples/modular/A01/A01 Catenary riser"
NOTE = ROOT / "docs/domains/risers/worked-configurations/a01-catenary-hand-check.md"

# Direct readings from A01 includes 03, 05, 06 and 07 (SI after te -> kg).
# Pipe 184.2262 kg/m, OD 0.3556 m, ID 0.254 m, contents 1000 kg/m^3,
# sea water 1025 kg/m^3.
W = (184.2262 + 1000 * math.pi * 0.254**2 / 4 - 1025 * math.pi * 0.3556**2 / 4) * G
# Vessel at x = -35 m; End A at vessel (37, -7.5) -> global (2, -7.5).
# Anchored End B at x = 57 m, 0.1778 m above the 100 m seabed.
H_TOP = 100 - 0.1778 - 7.5
SPAN = 57 - 2
LENGTH = 90 + 20 + 20


def test_a01_deck_extraction():
    inp = a01_inputs(MODEL)
    assert inp.water_depth_m == 100
    assert inp.segment_lengths_m == (90, 20, 20)
    assert inp.top_xz_m == pytest.approx((2, -7.5))
    assert inp.anchor_xz_m == pytest.approx((57, -99.8222))
    assert inp.submerged_weight_n_per_m == pytest.approx(W)
    assert W == pytest.approx(1305.26, abs=0.01)


def test_a01_catenary_closes_by_quadrature():
    """Integrate dx/ds = H/T and dz/ds = V/T over the suspended arc.

    The quadrature does not use the closed-form reach or length, so it is an
    independent check of the solved horizontal tension.
    """
    result = solve(a01_inputs(MODEL))
    h_n = result.horizontal_n
    s = result.suspended_length_m

    def tension(sigma):
        return math.hypot(h_n, W * sigma)

    reach, _ = quad(lambda sg: h_n / tension(sg), 0, s, epsabs=1e-12)
    rise, _ = quad(lambda sg: W * sg / tension(sg), 0, s, epsabs=1e-12)
    assert rise == pytest.approx(H_TOP, abs=1e-6)
    assert reach + (LENGTH - s) == pytest.approx(SPAN, abs=1e-6)
    assert result.touchdown_x_m == pytest.approx(2 + reach, abs=1e-6)
    # Effective tension rises by w times the height above touchdown.
    assert result.top_tension_n == pytest.approx(h_n + W * H_TOP, rel=1e-12)
    assert result.grounded_length_m == pytest.approx(LENGTH - s)


def test_a01_documented_values():
    inp = a01_inputs(MODEL)
    assert render(inp, solve(inp)) in NOTE.read_text(encoding="utf-8")


def test_changed_model_requires_review(tmp_path):
    shutil.copytree(MODEL, tmp_path / "model")
    lines = tmp_path / "model/includes/07_lines.yml"
    lines.write_text(lines.read_text(encoding="utf-8").replace("- 90\n", "- 95\n"),
                     encoding="utf-8")
    with pytest.raises(ValueError, match="A01 model changed"):
        a01_inputs(tmp_path / "model")


def test_short_line_without_touchdown_is_rejected():
    # Review round 2: a 110 m line passes the chord check (hypot(55, 92.3222)
    # = 107.46 m) but the grounded root needs about 120.24 m suspended, which
    # would report -10.24 m grounded. That root is not physical.
    import dataclasses

    short = dataclasses.replace(a01_inputs(MODEL), segment_lengths_m=(110.0,))
    with pytest.raises(ValueError, match="grounded length would be negative"):
        solve(short)
