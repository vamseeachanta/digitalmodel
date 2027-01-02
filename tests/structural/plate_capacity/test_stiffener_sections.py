"""Parallel-axis, plane stress and interaction checks on the legacy T sections."""

import importlib
from pathlib import Path
import runpy
import sys

import numpy as np
import pytest

ROOT = (Path(__file__).resolve().parents[3] /
        "src/digitalmodel/structural/plate_capacity/StiffnerBuckling_Cal")
DRAFTS = [f"StiffnerBuckling_Cal(Draft{i}).py" for i in (1, 2)]
ALL = DRAFTS + ["StiffnerBuckling_Cal.py", "plateBuckling.py"]


@pytest.fixture
def calculate(monkeypatch):
    monkeypatch.syspath_prepend(str(ROOT))
    for key in list(sys.modules):
        if key.split(".")[0] == "DataProvision":
            monkeypatch.delitem(sys.modules, key)
    params = importlib.import_module("DataProvision.parameters_stiffnerbuckling")

    def run(name=DRAFTS[1], **loads):
        for key, value in loads.items():
            monkeypatch.setattr(params, key, value)
        return runpy.run_path(str(ROOT / name))

    return run


@pytest.mark.parametrize("name", ALL)
def test_centroids_and_inertia(calculate, name):
    # Rectangles at y = 6, 312 and 622 (girder 618) mm, I = sum(bh³/12 + Ad²).
    r = calculate(name)
    assert r["Y_GA"] == pytest.approx(239.695652)
    assert r["Y_GGA"] == pytest.approx(165.12)
    assert r["EIe_Gx"] == pytest.approx(1254982829)
    assert r["EIe_GGx"] == pytest.approx(737414784)


@pytest.mark.parametrize("name", ALL)
def test_girder_torsion(calculate, name):
    r = calculate(name)
    assert r["Ie_GGx"] == pytest.approx(12 * 100**3 / 12)
    if name in DRAFTS:
        # T section with 5400 mm² web and 1200 mm² flange, 3500 mm restraint:
        # 6600/9000 · 2.528418 · 80812.8 · (9/600)² + 3.14² · 210105 · 1e6
        # / (3000 · 3500²) = 94.851 MPa (94.179 while the girder plate
        # interaction used the stress as its exponent).
        assert r["fE_GGT"] == pytest.approx(94.851, abs=.001)


@pytest.mark.parametrize("name", DRAFTS)
@pytest.mark.parametrize("t", [12, np.int32(14)])
def test_girder_plate_interaction_uses_c_exponent(calculate, name, t):
    # Girder plate field, s = 700 mm, l = 3500 mm: c = 2 - s/l = 1.8, the
    # same exponent form as the stiffener line. Panel stresses are the
    # script's fixed 2.28 / 7.04 / 0.138 ksi at 6.9 MPa/ksi.
    e, fy = 30450 * 6.9, 34 * 6.9
    sx, sy, tau = 2.28 * 6.9, 7.04 * 6.9, .138 * 6.9
    sj = (sx*sx + sy*sy - sx*sy + 3*tau*tau)**.5
    ratio = e * (t / 700)**2
    c = 1.8
    le = fy / sj * ((sx / (3.62*ratio))**c + (sy / (.9*ratio))**c
                    + (tau / (5*ratio))**c)**(1/c)
    x9 = sj / (fy / (1 + le**2)**.5)
    cc = 600 / 700 * (t / 9)**3 * (1 - min(x9, 1))**.5
    r = calculate(name, t_G=t)
    assert r["c142_G"] == pytest.approx(c, rel=1e-12)
    assert r["λe_GG"] == pytest.approx(le, rel=1e-12)
    assert r["x9"] == pytest.approx(x9, rel=1e-12)
    assert r["Beta_GG"] == pytest.approx((3*cc + .2) / (cc + .2), rel=1e-12)
    if t == 12:
        assert (r["λe_GG"], r["Beta_GG"]) == (
            pytest.approx(4.801916, abs=1e-6), pytest.approx(2.528418, abs=1e-6))


@pytest.mark.parametrize("name", ALL[2:])
def test_plane_stress(calculate, name):
    assert calculate(name)["σj_Gsd"] == pytest.approx(42.960983)


@pytest.mark.parametrize("name", DRAFTS)
def test_thin_plate(calculate, name, capsys):
    r = calculate(name, t_G=10)
    assert r["x3"] == pytest.approx(1.282585)
    assert "exceed" in capsys.readouterr().out
    assert (r["C133_G"], r["Beta_G"]) == (0, 1)


@pytest.mark.parametrize("name", DRAFTS)
def test_reduced_strength(calculate, name):
    r = calculate(name, L_G=6000, σxsd=75, τsd=0)
    assert r["λ_Gbar1"] == pytest.approx(.2444879)
    assert r["f3k_G"] == pytest.approx(211.044136)
    assert r["fk3_G"] == r["fk2_G"] < 234.6
    assert r["f3k_G"] == r["f2k_G"] < 234.6
    if name == DRAFTS[1]:
        assert r["NRd2_G"] == pytest.approx(18400 * r["f2k_G"] / 1.15)


def test_axial_area(calculate):
    r = calculate(σxsd=50, τsd=0)
    assert r["NSd_G"] == pytest.approx(920000)
    assert r["NRd_G"] == pytest.approx(3753600)


def test_governing_interactions(calculate):
    r = calculate(σysd=10)
    assert r["UMT11_G"] == r["UTM1_G"] == max(r[f"UT{i}1_G"] for i in range(1, 5))
    # 1.8291122 before the girder plate exponent fix; only NRd2_GG moves.
    assert r["UMT11_G"] == pytest.approx(1.8282304)
    assert r["UMT11_G"] - r["UT31_G"] == 0
    r = calculate(σxsd=80, τsd=0)
    # Default flange and restraint give fE,T = 441.659432 MPa.
    assert r["UMT2_G"] == pytest.approx(80 * 1.15 / 215.607046)


@pytest.mark.parametrize("name", DRAFTS)
def test_torsion_governs_stocky_column(calculate, name):
    r = calculate(name, B_G=np.int32(120), L_G=np.int32(4000), Lt_G=np.int32(4000),
                  σxsd=np.int32(190), σysd=np.int32(1), τsd=np.int32(0))
    # The draft's torsional curve, using the smaller root in rationalized form.
    # The plate interaction ratio 0.897835291 gives beta = 2.406017815.
    area = 700 * 12 + 600 * 10 + 120 * 20
    flange_inertia = 20 * 120**3 / 12
    elastic = (15600 / 13200 * 2.406017815 * 11712 * 6.9 / 60**2
               + (3.14 / 4000)**2 * 30450 * 6.9 * flange_inertia / 4400)
    slenderness = (234.6 / elastic)**.5
    b = 1 + .35 * (slenderness - .6) + slenderness**2
    strength = 2 * 234.6 / (b + (b*b - 4*slenderness**2)**.5)
    assert r["fE_GT"] == pytest.approx(elastic)
    assert r["λ_Gbar2"] < .2 and r["λT_G"] > .6
    assert r["f3k_G"] == r["ft3_G"] == pytest.approx(strength)
    if name == DRAFTS[1]:
        assert r["NSd_G"] == 190 * area
        assert r["NRd2_G"] == pytest.approx(area * strength / 1.15)
        assert r["UMT1_G"] == r["UMT2_G"] == pytest.approx(190 * 1.15 / strength)
        assert r["UMT1_G"] > 1


@pytest.mark.parametrize("name, field", [
    (DRAFTS[0], "B_G"), (DRAFTS[1], "B_G"),
    (DRAFTS[1], "σxsd"), (DRAFTS[1], "σysd"), (DRAFTS[1], "τsd"),
])
def test_invalid_flange_or_stress_is_refused(calculate, name, field):
    for bad in (np.nan, None, True, np.bool_(False), np.ma.masked, np.timedelta64(1, "s"),
                np.datetime64("2026-01-01"), 1j, "bad", np.ma.masked_all(3)):
        with pytest.raises((ValueError, TypeError), match=field):
            calculate(name, **{field: bad})


@pytest.mark.parametrize("shear", [0, 50])
def test_girder_shear(calculate, shear):
    r = calculate(σysd=0, τsd=shear)
    assert r["U12_GG"] == pytest.approx((shear / r["TRd_GG"])**2)
    assert r["TRd_GG"] == pytest.approx(.6 * 234.6 / 1.15)


@pytest.mark.parametrize("name", DRAFTS)
def test_short_restraint_uses_yield_before_column_reduction(calculate, name):
    r = calculate(name, L_G=np.int32(6000), Lt_G=np.int32(2000), σxsd=210, τsd=0)
    # Radius from the three centroidal rectangles. Use the rationalized
    # smaller root of the draft's column curve with the yield branch.
    radius = (1254982829 / 18400)**.5
    slenderness = 6000 / (3.14 * radius) * (34 / 30450)**.5
    mu = (.34 + .08 * (632 - 239.695652) / radius) * (slenderness - .2)
    b = 1 + mu + slenderness**2
    strength = 2 * 234.6 / (b + (b*b - 4*slenderness**2)**.5)
    assert r["λT_G"] == pytest.approx(.439069652)
    assert r["f3k_G"] == pytest.approx(strength)
    assert r["ft3_G"] == pytest.approx(234.6)
    if name == DRAFTS[1]:
        assert r["NSd_G"] > r["NRd_G"] > r["NRd2_G"]
        assert r["UMT1_G"] == r["UMT2_G"] == pytest.approx(210 * 1.15 / strength)


@pytest.mark.parametrize("name", DRAFTS)
def test_invalid_restraint_is_refused(calculate, name):
    for bad in (np.nan, None, True, np.bool_(False), np.ma.masked, np.timedelta64(1, "s"),
                np.datetime64("2026-01-01"), 1j, "bad", 0, -1):
        with pytest.raises((ValueError, TypeError), match="Lt_G"):
            calculate(name, Lt_G=bad)
