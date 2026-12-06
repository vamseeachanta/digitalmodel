"""#4277 item 39: the unity-limit search needs a feasible bracket.

Plane-stress von Mises with hoop stress h and axial stress s is
sqrt(s^2 - s*h + h^2). Its minimum over s is sqrt(3)/2 * abs(h), at s = h/2.
"""

import math
import re

import pytest

from digitalmodel.structural.analysis.wall_thickness import (
    DesignCode,
    PipeGeometry,
    PipeMaterial,
)
from digitalmodel.structural.analysis.wall_thickness_mt_report import (
    API_RP_1111_CONDITIONS,
    _find_limit_bisection,
    _trace_envelope,
    _von_mises_util_single,
    generate_mt_report,
)

A = 0.01  # m^2
Z = 0.0002  # m^3
ALLOW = 200e6  # Pa, f_d = 1.0 times SMYS


@pytest.mark.parametrize("vary", ["T", "M"])
@pytest.mark.parametrize("sign", [1, -1])
def test_infeasible_hoop_returns_empty_limit(vary, sign):
    """Hoop 300 MPa, allowable 200 MPa: minimum utilisation 0.866*1.5 = 1.299.

    At main the search reported 45.776 N and 29.297 N*m limits here.
    """
    limit = _find_limit_bisection(
        A, Z, 300e6, ALLOW, 1.0, T_fixed=0.0, M_fixed=0.0, vary=vary, search_sign=sign,
    )
    assert math.isnan(limit)


def test_bracket_starts_at_feasible_minimum():
    """Hoop 220 MPa: zero tension fails (1.1) but tension relieves it.

    s^2 - 220 s + 220^2 = 200^2 gives s = (220 + sqrt(14800)) / 2
    = 170.8276 MPa, so the tension limit is 170.8276e6 * 0.01 = 1.708276 MN.
    Compression only moves s away from h/2, so that direction is empty.
    """
    expected = (220e6 + math.sqrt(220e6**2 - 4 * (220e6**2 - ALLOW**2))) / 2 * A
    t_pos = _find_limit_bisection(
        A, Z, 220e6, ALLOW, 1.0, T_fixed=0.0, M_fixed=0.0, vary="T", search_sign=1,
    )
    t_neg = _find_limit_bisection(
        A, Z, 220e6, ALLOW, 1.0, T_fixed=0.0, M_fixed=0.0, vary="T", search_sign=-1,
    )
    assert t_pos == pytest.approx(expected, abs=100.0)
    assert expected == pytest.approx(1.708276e6, rel=1e-6)
    assert math.isnan(t_neg)


@pytest.mark.parametrize("hoop", [220e6, -220e6])
def test_one_sided_envelope_traces_both_tips_and_peak(hoop):
    limits = [
        _find_limit_bisection(A, Z, hoop, ALLOW, 1.0, 0.0, 0.0, "T", sign)
        for sign in (-1, 1)
    ]
    tensions, moments = _trace_envelope(A, Z, hoop, ALLOW, 1.0, *limits, 0.0, n_points=200)
    centre = hoop / 2
    radius = math.sqrt(ALLOW**2 - 0.75 * hoop**2)
    assert len(tensions) == len(moments) == 201
    assert tensions[0] == pytest.approx((centre - radius) * A, abs=100)
    assert tensions[-1] == pytest.approx((centre + radius) * A, abs=100)
    assert tensions[100] == pytest.approx(centre * A, abs=100)
    for tension, moment in zip(tensions, moments):
        expected = Z * (radius - abs(tension / A - centre))
        assert moment == pytest.approx(expected, abs=50)


@pytest.mark.parametrize("hoop", [ALLOW, -ALLOW])
def test_unity_at_origin_retains_zero_and_the_relieving_direction(hoop):
    relieving_sign = 1 if hoop > 0 else -1
    assert _find_limit_bisection(A, Z, hoop, ALLOW, 1.0, 0, 0, "M") == 0
    assert _find_limit_bisection(A, Z, hoop, ALLOW, 1.0, 0, 0, "T", -relieving_sign) == 0
    limit = _find_limit_bisection(A, Z, hoop, ALLOW, 1.0, 0, 0, "T", relieving_sign)
    assert limit == pytest.approx(hoop * A, abs=100)


def test_single_feasible_tension_at_minimum_utilisation():
    hoop = 200e6
    allowable = math.sqrt(0.75 * hoop**2)
    centre = hoop * A / 2
    limit = _find_limit_bisection(A, Z, hoop, allowable, 1.0, 0, 0, "T")
    assert limit == centre
    assert _find_limit_bisection(A, Z, hoop, allowable, 1.0, centre, 0, "M") == 0


def test_feasible_origin_is_unchanged():
    """Zero hoop: pure tension limit is ALLOW * A = 2.0 MN (100 N tolerance)."""
    t_pos = _find_limit_bisection(
        A, Z, 0.0, ALLOW, 1.0, T_fixed=0.0, M_fixed=0.0, vary="T", search_sign=1,
    )
    m_pos = _find_limit_bisection(
        A, Z, 0.0, ALLOW, 1.0, T_fixed=0.0, M_fixed=0.0, vary="M", search_sign=1,
    )
    assert t_pos == pytest.approx(2.0e6, abs=100.0)
    assert m_pos == pytest.approx(ALLOW * Z, abs=100.0)


@pytest.mark.parametrize("f_d", [0.6, 0.7, 0.8, 0.9, 1.0])
@pytest.mark.parametrize("hoop", [0.0, 50e6, 100e6, 150e6, 200e6, 250e6])
def test_feasible_envelope_tips_are_not_empty(hoop, f_d):
    """SMYS 448 MPa: zero load is feasible in all 30 cases (hoop <= 250 MPa).

    The traced envelope runs between the tension limits. A tip limit must lie
    on the feasible side, or the moment search at that tip reports NaN.
    """
    smys = 448e6
    assert _von_mises_util_single(0.0, 0.0, A, Z, hoop, f_d * smys) < 1.0
    tips = [
        _find_limit_bisection(
            A, Z, hoop, smys, f_d, T_fixed=0.0, M_fixed=0.0, vary="T", search_sign=s,
        )
        for s in (1, -1)
    ]
    for t_tip in tips:
        assert _von_mises_util_single(t_tip, 0.0, A, Z, hoop, f_d * smys) < 1.0
    _, m_vals = _trace_envelope(A, Z, hoop, smys, f_d, tips[1], tips[0], 0.0)
    assert not any(math.isnan(m) for m in m_vals)


@pytest.mark.parametrize("code", [DesignCode.API_RP_1111, DesignCode.API_STD_2RD])
def test_feasible_report_envelope_table_has_no_nan(code):
    """X65 OD 273.050 mm, WT 21.440 mm, CA 1.000 mm, Pi 20 MPa, Pe 10 MPa.

    At 28044612 the envelope data table printed "nan" at tension tips
    (API RP 1111: 3 cells, API STD 2RD: 1 cell).
    """
    html = generate_mt_report(
        geometry=PipeGeometry(
            outer_diameter=0.27305, wall_thickness=0.02144, corrosion_allowance=0.001,
        ),
        material=PipeMaterial(grade="X65", smys=448e6, smts=531e6),
        internal_pressure=20e6,
        external_pressure=10e6,
        code=code,
    )
    assert re.findall(r"<td[^>]*>\s*nan\s*</td>", html, flags=re.IGNORECASE) == []


@pytest.mark.parametrize("hoop_ratio", [1.1, 1.2, 2.0])
def test_report_moments_match_the_tension_in_each_row(hoop_ratio):
    geometry = PipeGeometry(outer_diameter=0.5, wall_thickness=0.01)
    material = PipeMaterial(grade="test", smys=300e6, smts=400e6)
    hoop = hoop_ratio * material.smys * API_RP_1111_CONDITIONS[0]["f_d"]
    inner = geometry.outer_diameter - 2 * geometry.wall_thickness
    html = generate_mt_report(
        geometry=geometry, material=material,
        internal_pressure=hoop * 2 * geometry.wall_thickness / inner,
        external_pressure=0, code=DesignCode.API_RP_1111,
    )
    table = html.split("<h3>Envelope Data", 1)[1].split("</div>", 1)[0]
    rows = re.findall(r"<tr>(<td>.*?)</tr>", table)
    if hoop_ratio == 2.0:
        assert not rows
        assert "No feasible tension" in table
        return
    assert len(rows) == 21
    area = math.pi / 4 * (geometry.outer_diameter**2 - inner**2)
    modulus = math.pi / (32 * geometry.outer_diameter) * (geometry.outer_diameter**4 - inner**4)
    for row in rows:
        tension_kn, *moments = re.findall(r"<td>(.*?)</td>", row)
        tension = float(tension_kn) * 1000
        assert math.isfinite(tension)
        assert len(moments) == len(API_RP_1111_CONDITIONS)
        for value, condition in zip(moments, API_RP_1111_CONDITIONS):
            discriminant = (material.smys * condition["f_d"])**2 - 0.75 * hoop**2
            if discriminant < 0:
                assert value == "Infeasible"
                continue
            moment = modulus * (math.sqrt(discriminant) - abs(tension / area - hoop / 2))
            # The displayed tension is rounded to the nearest kN.
            tolerance = modulus * 500 / area + 100
            if moment < -tolerance:
                assert value == "Infeasible"
            else:
                assert float(value) * 1000 == pytest.approx(moment, abs=tolerance)
