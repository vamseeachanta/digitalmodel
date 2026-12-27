"""Parallel-axis, plane stress and interaction checks on the legacy T sections."""

import importlib
from pathlib import Path
import runpy
import sys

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
        # T section with 5400 mm² web and 1200 mm² flange, 3500 mm restraint.
        assert r["fE_GGT"] == pytest.approx(94.179, abs=.001)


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
    assert r["UMT11_G"] == pytest.approx(1.8291122)
    r = calculate(σxsd=80, τsd=0)
    assert r["UMT2_G"] == pytest.approx(80 * 1.15 / 234.6)


@pytest.mark.parametrize("shear", [0, 50])
def test_girder_shear(calculate, shear):
    r = calculate(σysd=0, τsd=shear)
    assert r["U12_GG"] == pytest.approx((shear / r["TRd_GG"])**2)
    assert r["TRd_GG"] == pytest.approx(.6 * 234.6 / 1.15)
