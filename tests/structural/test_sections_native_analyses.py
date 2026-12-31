"""Native sectionproperties warping and plastic analyses through the wrappers (#587).

``_analyze_section`` runs the library's geometric, warping and plastic solvers.
These tests run them and compare the results with closed forms.

* Plastic moduli of sharp-cornered shapes are exact sums of first moments:
  rectangle b*d**2/4; doubly symmetric I-section
  Zx = b*tf*(d - tf) + tw*(d - 2*tf)**2/4 and Zy = 2*tf*b**2/4 + (d - 2*tf)*tw**2/4.
  For 200 x 100 x 10 x 6 mm: Zx = 190,000 + 48,600 = 238,600 mm3 and
  Zy = 50,000 + 1,620 = 51,620 mm3.
* Torsion constant of a solid a x b rectangle (a >= b), Saint-Venant series
  (Timoshenko and Goodier, Theory of Elasticity; assumed, book not opened):
  J = a*b**3*(1/3 - 64/pi**5*(b/a)*sum over odd n of tanh(n*pi*a/(2*b))/n**5).
  For 100 x 20 mm: J = 233,053.4 mm4.
* Warping constant of a sharp doubly symmetric I-section, thin-walled theory
  (assumed): Cw = (tf*b**3/12)*(d - tf)**2/2 = 1.5042e10 mm6. Thin-walled
  theory ignores the web-flange overlap, so the tolerance is 1 %.
"""

from __future__ import annotations

import math

import pytest

pytest.importorskip("sectionproperties")

from digitalmodel.sections import compute_custom, compute_i_section  # noqa: E402

D, B, TF, TW = 200.0, 100.0, 10.0, 6.0


@pytest.fixture(scope="module")
def sharp_i():
    return compute_i_section(d=D, b=B, t_f=TF, t_w=TW, r=0, n_r=0, mesh_size=25)


@pytest.fixture(scope="module")
def rectangle():
    return compute_custom([(0, 0), (100, 0), (100, 20), (0, 20)], mesh_size=5)


def test_i_section_plastic_moduli_are_exact(sharp_i):
    zx = B * TF * (D - TF) + TW * (D - 2 * TF) ** 2 / 4
    zy = 2 * TF * B**2 / 4 + (D - 2 * TF) * TW**2 / 4
    assert (zx, zy) == (238_600.0, 51_620.0)
    assert sharp_i.zx == pytest.approx(zx, rel=1e-9)
    assert sharp_i.zy == pytest.approx(zy, rel=1e-9)


def test_rectangle_plastic_moduli_are_exact(rectangle):
    assert rectangle.zx == pytest.approx(100 * 20**2 / 4, rel=1e-9)
    assert rectangle.zy == pytest.approx(20 * 100**2 / 4, rel=1e-9)


def test_rectangle_torsion_constant_matches_series(rectangle):
    a, b = 100.0, 20.0
    series = sum(math.tanh(n * math.pi * a / (2 * b)) / n**5 for n in range(1, 400, 2))
    exact = a * b**3 * (1 / 3 - 64 / math.pi**5 * (b / a) * series)
    assert exact == pytest.approx(233_053.4, abs=0.1)
    assert rectangle.j == pytest.approx(exact, rel=5e-4)


def test_i_section_warping_constant_matches_thin_walled_theory(sharp_i):
    cw = TF * B**3 / 12 * (D - TF) ** 2 / 2
    assert cw == pytest.approx(1.5042e10, rel=1e-4)
    assert sharp_i.cw == pytest.approx(cw, rel=1e-2)
