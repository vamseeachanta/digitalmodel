"""Independent force balance and sine-series solution for public B01 (#3958)."""

import math
import shutil
from pathlib import Path

import numpy as np
import pytest
from scipy.linalg import eigh

from digitalmodel.drilling_riser.global_model.b01 import b01_elements, hand_check, render

ROOT = Path(__file__).resolve().parents[3]
MODEL = ROOT / "docs/domains/orcaflex/examples/modular/B01/B01 Drilling riser"
NOTE = ROOT / "docs/domains/risers/worked-configurations/b01-hand-check.md"

# Direct readings from B01 includes 03, 05, 07, 08 and 11. Use radii in m.
# At the initial ring height each spring falls between (4 m, 2800 kN)
# and (8 m, 3000 kN). Project all four forces and deduct the 1 kg ring.
SPAN = math.hypot(5, 2.8)
TOP = 4 * (2_800_000 + 50_000 * (SPAN - 4)) * 5 / SPAN - 9.80665
MASS = math.pi * (7850 * (0.325**2 - 0.3**2) + 2200 * 0.3**2)
WATER = math.pi * 1025 * 0.325**2
EI = 212e9 * math.pi / 4 * (0.325**4 - 0.3**4)
BOTTOM = TOP - 9.80665 * (1020 * MASS - 1000 * WATER)


def test_b01_line_balance_and_waterline():
    elements = b01_elements(MODEL)
    assert len(elements) == 204  # 1020 m / 5 m
    assert elements[0].te_top_n == pytest.approx(TOP)
    assert elements[3].te_bottom_n == pytest.approx(TOP - 20 * MASS * 9.80665)
    assert elements[-1].te_bottom_n == pytest.approx(BOTTOM)
    for i, element in enumerate(elements):
        assert element.ei_nm2 == pytest.approx(EI)
        assert element.mass_per_m_kg == pytest.approx(MASS if i < 4 else MASS + WATER)


def sine_periods():
    """Rayleigh-Ritz energy integrals, independent of the Hermite element matrices.

    For pinned ends use sin(n*pi*x/L). Integrate EI*u''v'' + T*u'v'
    and m*u*v separately above and below the waterline by Gauss quadrature.
    """
    k = np.arange(1, 41)[:, None] * np.pi / 1020
    points, weights = np.polynomial.legendre.leggauss(100)
    stiffness = np.diag(EI * 510 * k[:, 0] ** 4)
    inertia = np.zeros_like(stiffness)
    for start, half_length, added in [(0, 10, 0), (20, 500, WATER)]:
        x = start + half_length * (points + 1)
        tension = TOP - 9.80665 * (x * MASS - added * (x - start))
        shape = np.sin(k * x)
        slope = k * np.cos(k * x)
        stiffness += (slope * tension * weights * half_length) @ slope.T
        inertia += (shape * (MASS + added) * weights * half_length) @ shape.T
    return 2 * np.pi / np.sqrt(eigh(stiffness, inertia, eigvals_only=True)[:5])


def test_b01_fundamental_first_and_documented_results():
    result = hand_check(MODEL)
    assert result.ring_n == pytest.approx(TOP)
    assert result.flex_joint_n == pytest.approx(BOTTOM)
    # Assumed numerical tolerance for the two discretisations, not solver agreement.
    assert result.periods_s == pytest.approx(sine_periods(), rel=0.0001)
    assert render(result) in NOTE.read_text(encoding="utf-8")


def test_changed_model_requires_review(tmp_path):
    (tmp_path / "master.yml").write_text("[]\n", encoding="utf-8")
    with pytest.raises(ValueError, match="B01"):
        b01_elements(tmp_path)


def test_changed_link_curve_requires_review(tmp_path):
    shutil.copytree(MODEL, tmp_path / "model")
    links = tmp_path / "model/includes/11_links.yml"
    links.write_text(links.read_text(encoding="utf-8").replace("2800", "2900"), encoding="utf-8")
    with pytest.raises(ValueError, match="B01 model changed"):
        b01_elements(tmp_path / "model")
