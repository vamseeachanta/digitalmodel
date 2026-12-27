"""#8922 second read: the M-T report must deduct the corrosion allowance once.

``generate_mt_report`` builds the API STD 2RD Method 2 collapse capacity on
``replace(geometry, wall_thickness=geometry.t2)``. That geometry keeps the
corrosion allowance, so ``_collapse_pressures`` must read ``wall_thickness``.
If it read ``t2``, the wall would be t - 2 CA.

Case: OD 0.5 m, t 20 mm, CA 4 mm, SMYS 450 MPa, SMTS 530 MPa, E 207 GPa,
nu 0.3, so t_min = 16 mm and t_min/D = 0.032:
  p_el = 2 E (t/D)^3 / (1 - nu^2) = 414e9 x 3.2768e-5 / 0.91 = 14.907640 MPa
  p_y  = 2 SMYS t/D = 2 x 450e6 x 0.032 = 28.8 MPa
  p_c  = p_y p_el / sqrt(p_y^2 + p_el^2) = 13.239148 MPa
On a 12 mm wall (t - 2 CA, t/D = 0.024) the same formulas give 6.038408 MPa.
"""

import math

import pytest

from digitalmodel.structural.analysis import wall_thickness_mt_report as mt
from digitalmodel.structural.analysis.wall_thickness import (
    DesignCode,
    PipeGeometry,
    PipeMaterial,
)

MATERIAL = PipeMaterial(grade="X65", smys=450e6, smts=530e6)


def _expected_collapse(D, t, E=207e9, nu=0.3, smys=450e6):
    p_el = 2 * E * (t / D) ** 3 / (1 - nu**2)
    p_y = 2 * smys * t / D
    return p_y * p_el / math.sqrt(p_y**2 + p_el**2)


def _capture_method2_capacity(monkeypatch):
    captured = []
    original = mt._trace_envelope_method2

    def spy(*args, **kwargs):
        captured.append(kwargs["p_capacity"])
        return original(*args, **kwargs)

    monkeypatch.setattr(mt, "_trace_envelope_method2", spy)
    return captured


@pytest.mark.parametrize("p_e", [0.0, 4e6])
def test_method2_collapse_capacity_uses_t_minus_ca_once(monkeypatch, p_e):
    captured = _capture_method2_capacity(monkeypatch)
    geometry = PipeGeometry(
        outer_diameter=0.5, wall_thickness=0.020, corrosion_allowance=0.004,
    )
    mt.generate_mt_report(
        geometry, MATERIAL, internal_pressure=0.0, external_pressure=p_e,
        code=DesignCode.API_STD_2RD,
    )
    assert captured, "Method 2 envelope was not traced"
    assert _expected_collapse(0.5, 0.016) == pytest.approx(13.239148e6, rel=1e-7)
    for p_cap in captured:
        assert p_cap == pytest.approx(13.239148e6, rel=1e-7)
        assert p_cap != pytest.approx(6.038408e6, rel=1e-3)


@pytest.mark.parametrize("p", [0.0, 1e6])
def test_report_builds_when_ca_is_half_the_wall(monkeypatch, p):
    """CA 10 mm on a 20 mm wall leaves 10 mm: the report must still build."""
    captured = _capture_method2_capacity(monkeypatch)
    geometry = PipeGeometry(
        outer_diameter=0.5, wall_thickness=0.020, corrosion_allowance=0.010,
    )
    html = mt.generate_mt_report(
        geometry, MATERIAL, internal_pressure=p, external_pressure=p,
        code=DesignCode.API_STD_2RD,
    )
    assert "<html" in html.lower()
    # p_net = 0 takes the collapse branch, on the 10 mm remaining wall.
    expected = _expected_collapse(0.5, 0.010)
    assert captured and all(c == pytest.approx(expected, rel=1e-12) for c in captured)
