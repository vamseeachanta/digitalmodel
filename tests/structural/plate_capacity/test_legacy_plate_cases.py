"""Worked legacy plate checks in ft and ksi, using the script branch equations."""

import importlib
from math import sqrt
from pathlib import Path
import runpy
import sys

import pytest

ROOT = Path(__file__).resolve().parents[3] / "src/digitalmodel/structural/plate_capacity"
PLOTS = ROOT / "PlateBuckling_Plots" / "DataProvision"
ARCHIVE = ROOT / "z_superseded"
CASES = [ROOT, PLOTS, ARCHIVE]


def calculate(monkeypatch, folder, col="G", **inputs):
    for key in list(sys.modules):
        if key.split(".")[0] == "DataProvision":
            monkeypatch.delitem(sys.modules, key)
    monkeypatch.syspath_prepend(str(folder.parent if folder == PLOTS else ROOT))
    plain = folder == ARCHIVE and col in ("G", "Rev1")
    module = "parameters" if plain else "parameters_Col_All"
    params = importlib.import_module("DataProvision." + module)
    tag = "" if plain else "_" + col
    names = {"x": "σ" + tag[1:] + "_xx", "y": "σ" + tag[1:] + "_yy"}
    for name, value in inputs.items():
        monkeypatch.setattr(params, names.get(name, name + tag), value)
    file = "plateBucklingCal" + tag.replace("I", "i") + ".py"
    if col == "Rev1":
        file = "plateBuckling(Rev1).py"
    return runpy.run_path(str(folder / file))


@pytest.mark.parametrize("folder", CASES)
@pytest.mark.parametrize("y,tau", [(11, 6), (10, 10), (11.25, 4)])
def test_transverse_and_shear(monkeypatch, folder, y, tau):
    r = calculate(monkeypatch, folder, "K", x=0, y=y, τ=tau, D=0)
    expected = sqrt((y / r["σy_rd"])**2 + (tau * 1.15 * sqrt(3)/34)**2)
    assert r["BiaxialK" if folder == PLOTS else "Biaxial"] == pytest.approx(expected)
    assert expected > 1


@pytest.mark.parametrize("folder", CASES)
@pytest.mark.parametrize("t,tau", [(.025, 16), (.023, 15), (.018, 15)])
def test_shear_branches(monkeypatch, folder, t, tau):
    r = calculate(monkeypatch, folder, t=t, x=0, y=0, τ=tau)
    lam = .795 * 2.30/t * sqrt(34/(30450*(5.34 + 4*(2.30/8.82)**2)))
    shear = .9/lam if lam > 1.2 else 1 - .625*(lam - .8)
    combined = 1/lam**2 if lam > 1.25 else 1 - .8*(lam - .8)
    ratio = tau * 1.15 * sqrt(3)/34
    suffix = "G" if folder == PLOTS else ""
    assert r["Shear"+suffix] == pytest.approx(ratio/shear)
    assert r["Biaxial"+suffix] == pytest.approx(ratio/combined)
    assert r["τ_rd"] == pytest.approx(34*shear/(1.15*sqrt(3)))


@pytest.mark.parametrize("folder", CASES)
def test_yield_cap(monkeypatch, folder):
    r = calculate(monkeypatch, folder, t=.08, x=31, y=0, τ=0)
    assert r["σxrd"] == pytest.approx(34/1.15)
    assert r["LongitudinalG" if folder == PLOTS else "Longitudinal"] == pytest.approx(1.048529)


@pytest.mark.parametrize("folder", CASES)
def test_depth(monkeypatch, folder):
    r = calculate(monkeypatch, folder, D=500, y=12)
    assert r["p_Sd_ksi"] == pytest.approx(.743893)
    assert r["TransverseG" if folder == PLOTS else "Transverse"] == pytest.approx(1.027504)


@pytest.mark.parametrize("folder", CASES)
@pytest.mark.parametrize("col", "GHIJK")
def test_column_material_and_support(monkeypatch, folder, col):
    r = calculate(monkeypatch, folder, col, f=30, E=29000, p=.28, t=.046, s=2.30)
    base = 3.14159**2 * 29000 * .02**2 / (12*(1-.28**2))
    assert r["σ_kx"] == 30
    assert r["σExx_Simp"] == pytest.approx(4*base)
    assert r["σExx_side"] == pytest.approx(7*base)


@pytest.mark.parametrize("folder", CASES)
def test_h_factor(monkeypatch, folder):
    r = calculate(monkeypatch, folder, "H", k4=.26, y=9)
    a = 1.3 * .033/8.67 * sqrt(30450/34)
    kp = 1 - (.05*2.30/.033-.75)*(r["p_Sd_ksi"]/34 - 2*(.033/2.30)**2)
    assert r["σy_rd"] == pytest.approx((a + .26*(1-a))*34*kp/1.15)


@pytest.mark.parametrize("folder", CASES)
@pytest.mark.parametrize("col,mm", [("J", 13), ("K", 12)])
def test_metric_geometry(monkeypatch, folder, col, mm):
    r = calculate(monkeypatch, folder, col)
    assert 34/r["λx_side"]**2 == pytest.approx(7*3.14159**2*30450/10.92*(mm/700)**2)


@pytest.mark.parametrize("folder", CASES)
@pytest.mark.parametrize("col", "HI")
def test_unrounded_kappa(monkeypatch, folder, col):
    r = calculate(monkeypatch, folder, col)
    lam = 1.1*(2.30/.033)*sqrt(34/30450)
    assert r["k4_"+col] == pytest.approx(.5/lam**2 + .07)


@pytest.mark.parametrize("folder,col", [(PLOTS, "G"), (ARCHIVE, "G"), (ARCHIVE, "Rev1")])
def test_ultimate_shear(monkeypatch, folder, col):
    r = calculate(monkeypatch, folder, col, x=0, y=0, τ=19)
    suffix = "G" if folder == PLOTS else ""
    assert r[f"ηue{suffix}_simp"] == pytest.approx(1.015597)
    for support in ("simp", "side"):
        lam = r["λe_"+support]
        assert r[f"ηue{suffix}_{support}"] == pytest.approx(19*sqrt(3)*sqrt(1+lam**4)/34)


@pytest.mark.parametrize("folder,col", [(folder, "G") for folder in CASES] + [(ARCHIVE, "Rev1")])
@pytest.mark.parametrize("tau", [0, -5])
def test_zero_and_reversed_shear(monkeypatch, folder, col, tau):
    r = calculate(monkeypatch, folder, col, x=0, y=0, τ=tau)
    suffix = "G" if folder == PLOTS else ""
    for support in ("simp", "side"):
        for check in ("ηsz", "ηuz", "ηse", "ηue"):
            value = r[f"{check}{suffix}_{support}"]
            assert value > 0 if tau else value == 0
    if col != "Rev1":
        assert r["Biaxial"+suffix] == pytest.approx(abs(tau)*1.15*sqrt(3)/34)


@pytest.mark.parametrize("folder", [ROOT, PLOTS])
@pytest.mark.parametrize("key,value", [
    ("t", -.046), ("t", 0), ("s", None), ("l", ""), ("D", float("nan")),
    ("D", -1), ("E", 0), ("p", .5), ("f", -1), ("τ", True), ("x", float("inf")),
])
def test_invalid_inputs(monkeypatch, folder, key, value):
    with pytest.raises(ValueError):
        calculate(monkeypatch, folder, **{key: value})


@pytest.mark.parametrize("col,vm", [("Rev1", 1.311488), ("H", 2.475884)])
def test_archived_inputs(monkeypatch, col, vm):
    assert calculate(monkeypatch, ARCHIVE, col)["σ_e1"] == pytest.approx(vm)


@pytest.mark.parametrize("axis,file", [("x", "Long"), ("y", "Tranverse"), ("z", "Shear")])
def test_plotted_ultimate_resistances(monkeypatch, axis, file):
    import matplotlib.pyplot as plt

    monkeypatch.setattr(plt, "show", lambda: None)
    for key in list(sys.modules):
        if key.split(".")[0] == "DataProvision":
            monkeypatch.delitem(sys.modules, key)
    monkeypatch.syspath_prepend(str(PLOTS.parent))
    # Force either side of the branch for each plotted component.
    params = importlib.import_module("DataProvision.parameters_Col_All")
    for col, thickness in zip("GH", [.02, .2]):
        monkeypatch.setattr(params, "t_" + col, thickness)
    result = runpy.run_path(str(PLOTS.parent / f"plateBucklingCal_{file} Resistance.py"))
    try:
        for support, panel in [("simp", "ax2"), ("side", "ax4")]:
            stresses = result[panel].lines[0].get_ydata()
            for col, stress in zip("GH", stresses):
                r = vars(sys.modules["DataProvision.plateBucklingCal_" + col])
                lam = r["λ" + ("τ" if axis == "z" else axis) + "_" + support]
                strength = 34 / sqrt(3) if axis == "z" else 34
                resistance = strength / (sqrt(1 + lam**4) if lam < 1 else sqrt(2)*lam)
                assert stress == pytest.approx(resistance)
    finally:
        plt.close(result["fig"])


@pytest.mark.parametrize("folder", CASES)
def test_independent_column_strength(monkeypatch, folder):
    r = calculate(monkeypatch, folder, f=24, x=21)
    assert r["LongitudinalG" if folder == PLOTS else "Longitudinal"] == pytest.approx(1.057147)
    r = calculate(monkeypatch, folder, "J", f=34)
    assert r["τ_rd"] == pytest.approx(17.069486)
