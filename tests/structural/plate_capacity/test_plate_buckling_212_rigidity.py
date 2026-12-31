# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Plate-rigidity grouping of the legacy PlateBuckling_212 script (#7844, F2).

The script evaluates elastic plate buckling stresses of the form
k pi^2 E / (12 (1 - nu^2)) (t/b)^2. Expected values are hand formulas written
here. The script's steel constant 2.710e7 psi is a legacy approximation.
For E = 30e6 psi and nu = 0.3, pi^2 E / (12 (1 - nu^2)) rounds to
2.711e+07 psi at four significant figures.

The script runs at module scope and imports a stored input provider by an
absolute name; the test injects its own inputs under that name, so neither the
provider nor its dependencies are read.
"""
import math
from pathlib import Path
import runpy
import sys
import types

import numpy as np
import pytest

SCRIPT = (Path(__file__).resolve().parents[3]
          / "src/digitalmodel/structural/plate_capacity/PlateBuckling_212.py")
PROVIDER = "DataProvision.parameters_Buckling212_All"
PI = 3.14159  # the script's approximation of pi

# Synthetic inputs in the script's unit system (inches, psi).
INPUTS = {
    "l1_p": 87.0, "b_p": 23.0, "t_p": 0.460, "v": 0.3,
    "E": 30.0e6, "E_t": 25.0e6, "sig_y": 36000.0,
    "sig_1": 15000.0, "sig_2": 10000.0,
    "k_1": 0.425, "k_3": 4.0, "k_5": 0.425,
    "lam_2": 1.0, "l2_p": 1.0, "l3_p": 0.8, "x2": 50.0,
}


@pytest.fixture()
def results(monkeypatch):
    package = types.ModuleType("DataProvision")
    provider = types.ModuleType(PROVIDER)
    provider.__dict__.update(INPUTS)
    monkeypatch.setitem(sys.modules, "DataProvision", package)
    monkeypatch.setitem(sys.modules, PROVIDER, provider)
    return runpy.run_path(str(SCRIPT))


def base(nu=INPUTS["v"]):
    """pi^2 E / (12 (1 - nu^2)) (t/b)^2, psi, with the script's pi."""
    return (PI**2 * INPUTS["E"] / (12 * (1 - nu**2))
            * (INPUTS["t_p"] / INPUTS["b_p"]) ** 2)


def test_synthetic_panel_and_loading(results):
    # Independent 87 x 23 in panel with t/b = 1/50, loaded to 5/12 of yield.
    assert results["l1_p"] == 87 and results["b_p"] == 23
    assert results["t_p"] == results["b_p"] / results["x2"] == 0.460
    assert results["sig_1"] == results["sig_y"] * 5 / 12 == 15000
    assert results["sig_2"] == 10000


def test_pc_g2_pass_cites_corrected_script_and_regression():
    pack = (SCRIPT.parent / "docs/agent-pack.md").read_text(encoding="utf-8")
    for start in ("| G2 |", "| Elastic stress differs"):
        row = next(line for line in pack.splitlines() if line.startswith(start))
        assert "b807a3deb6" in row
        assert "PlateBuckling_212.py" in row and Path(__file__).name in row


def test_edge_compression_divides_by_one_minus_nu_squared(results):
    # 0.425 x 9.869588 x 30e6 / 10.92 x (0.460/23)^2 = 4609.4 psi
    expected = INPUTS["k_1"] * base()
    assert expected == pytest.approx(4609.42, rel=1e-5)
    assert results["sig_cr1"] == pytest.approx(expected, rel=1e-12)


def test_tangent_modulus_variants(results):
    lam = INPUTS["E_t"] / INPUTS["E"]
    assert results["sig_cr2"] == pytest.approx(INPUTS["k_1"] * lam * base(), rel=1e-12)
    assert results["sig_cr3"] == pytest.approx(
        INPUTS["k_1"] * math.sqrt(lam) * base(), rel=1e-12)


def test_rigidity_matches_the_script_steel_constant(results):
    coefficient = base() / (INPUTS["t_p"] / INPUTS["b_p"])**2
    assert coefficient == pytest.approx(27114252.00, abs=0.01)
    assert f"{coefficient:.3e} psi" in __doc__
    assert results["sig_cr3"] == pytest.approx(results["sig_cr4"], rel=1e-3)


def test_shear_and_table_3_stresses(results):
    k_2 = 5.34 + 4 * (INPUTS["b_p"] / INPUTS["l1_p"]) ** 2  # long panel, l >= b
    k_4 = (INPUTS["l3_p"] + 1 / INPUTS["l3_p"]) ** 2
    assert results["t_cr1"] == pytest.approx(k_2 * base(), rel=1e-12)
    assert results["sig_cr7"] == pytest.approx(math.sqrt(3) * k_2 * base(), rel=1e-12)
    assert results["t_cr2"] == pytest.approx(k_2 * base(), rel=1e-12)
    assert results["sig_cr8"] == pytest.approx(
        math.sqrt(3) * INPUTS["k_3"] * base(), rel=1e-12)
    assert results["sig_cr9"] == pytest.approx(math.sqrt(3) * k_4 * base(), rel=1e-12)


def run(monkeypatch, **overrides):
    package = types.ModuleType("DataProvision")
    provider = types.ModuleType(PROVIDER)
    provider.__dict__.update({**INPUTS, **overrides})
    monkeypatch.setitem(sys.modules, "DataProvision", package)
    monkeypatch.setitem(sys.modules, PROVIDER, provider)
    return runpy.run_path(str(SCRIPT))


def test_shear_coefficient_uses_the_side_ratio(results):
    # 23/87 = 0.264368, squared 0.069891, giving k = 5.34 + 0.279561 = 5.619561.
    assert results["k_2"] == pytest.approx(5.619561, abs=5e-7)
    assert results["t_cr1"] == pytest.approx(60948.08, rel=1e-6)


def test_shear_coefficient_does_not_depend_on_the_length_unit(monkeypatch):
    inches = run(monkeypatch)["k_2"]
    mm = run(monkeypatch, **{key: INPUTS[key] * 25.4 for key in ("l1_p", "b_p", "t_p")})
    assert mm["k_2"] == pytest.approx(inches, rel=1e-12)


def test_short_panel_branch(monkeypatch):
    # l < b: k = 4 + 5.34 (b/l)^2, stress still on (t/b)^2.
    out = run(monkeypatch, l1_p=INPUTS["b_p"] / 2)
    assert out["k_2"] == pytest.approx(4 + 5.34 * 2.0**2, rel=1e-12)  # 25.36


@pytest.mark.parametrize("length", [23.0, 0.1 * 230, np.float64(23.0), np.int32(23)])
def test_square_panel_edge(monkeypatch, length):
    # On l = b both branches give 9.34; built from decimal steps and NumPy types.
    out = run(monkeypatch, l1_p=length)
    assert math.isclose(out["k_2"], 9.34, rel_tol=1e-9)


@pytest.mark.parametrize("name", ["l1_p", "b_p", "t_p", "E", "E_t", "sig_y", "k_1",
                                  "k_3", "k_5", "l3_p", "x2"])
@pytest.mark.parametrize("bad", [0.0, -27.6, math.nan, math.inf, True, np.bool_(True),
                                 None, "27.6", 27.6j])
def test_bad_lengths_are_refused(monkeypatch, name, bad):
    with pytest.raises((ValueError, TypeError)):
        run(monkeypatch, **{name: bad})


@pytest.mark.parametrize("name", ["sig_1", "sig_2", "lam_2", "l2_p"])
@pytest.mark.parametrize("bad", [math.nan, True, None, "1", 1j])
def test_bad_loads_are_refused(monkeypatch, name, bad):
    with pytest.raises((ValueError, TypeError)):
        run(monkeypatch, **{name: bad})


@pytest.mark.parametrize("nu", [0.5, 0.5000000001, -0.1, math.nan, True, None, "0.3", 0.3j])
def test_poisson_ratio_range(monkeypatch, nu):
    with pytest.raises((ValueError, TypeError)):
        run(monkeypatch, v=nu)


def test_poisson_ratio_edges_accepted(monkeypatch):
    assert run(monkeypatch, v=0.0)["v"] == 0.0
    assert run(monkeypatch, v=np.float32(0.3))["v"] == pytest.approx(0.3, rel=1e-7)


def test_stress_curves_and_loads(monkeypatch):
    # H6 and H7. Synthetic square, MIT 2.080J (Fall 2013), Lecture 11
    # §11.2, Eqs. 11.15–11.16: m = 1 gives k = 4. Only k is sourced
    # there. The empirical constants and strip areas are legacy assumptions.
    out = run(monkeypatch, l1_p=25, b_p=25, t_p=0.25, k_1=4, k_5=4,
              sig_y=36000, sig_1=24000, sig_2=8000, x2=40)
    assert out["sig_cr1"] == pytest.approx(4 * math.pi**2 * 30e6 / 10.92e4, rel=2e-6)
    assert out["x1"] == 50
    assert out["n"] == pytest.approx(400 / 53)
    assert out["sig_cr10"] == pytest.approx(64800 - 20000 / 53, rel=1e-12)
    assert out["sig_cr10"] > out["sig_y"]
    assert out["capacity_status"] == "NOT_EVALUATED"
    assert out["sig_cr11"] == pytest.approx(7864.1424, rel=1e-12)
    assert out["sig_cr12"] == pytest.approx(12287.7225, rel=1e-12)
    assert (out["a_1"], out["a_2"], out["a_3"]) == (5, 1.25, 1.125)
    assert out["p_1"] == pytest.approx(61438.6125, rel=1e-12)
    assert out["P_2"] == 39000
    assert out["p_3"] == 30000


@pytest.mark.parametrize("name", ["sig_1", "sig_2"])
@pytest.mark.parametrize("bad", [-1, math.nextafter(INPUTS["sig_y"], math.inf)])
def test_compression_outside_assumed_range_is_refused(monkeypatch, name, bad):
    with pytest.raises(ValueError, match=name):
        run(monkeypatch, **{name: bad})


def test_zero_compression_and_equal_curve_abscissas(monkeypatch):
    out = run(monkeypatch, b_p=20, t_p=0.25, k_5=4, x2=40, sig_1=0, sig_2=0)
    assert out["P_2"] == out["p_3"] == 0
    assert out["sig_cr11"] == out["sig_cr12"] == pytest.approx(12287.7225)
    assert out["capacity_status"] == "NOT_EVALUATED"


@pytest.mark.parametrize("name", ["b_p", "t_p", "k_5", "x2", "sig_y", "sig_1", "sig_2"])
@pytest.mark.parametrize("bad", [math.nan, math.inf, -math.inf, None, False, np.bool_(True), "1", 1j])
def test_curve_api_refuses_invalid_scalars(name, bad):
    from digitalmodel.structural.plate_capacity.stress_curve_212 import stress_curve_212

    inputs = {key: INPUTS[key] for key in ("b_p", "t_p", "k_5", "x2", "sig_y", "sig_1", "sig_2")}
    inputs[name] = bad
    with pytest.raises((TypeError, ValueError), match=name):
        stress_curve_212(**inputs)


@pytest.mark.parametrize("changes, field", [
    ({"b_p": 1e5}, "sig_cr10"),  # negative extrapolation
    ({"t_p": 1e-310}, "x1"),
    ({"x2": 1e-200}, "sig_cr12"),
    ({"x2": 1e200}, "sig_cr12"),
    ({"x2": 5e-151}, "p_1"),  # finite stress but force overflows
    ({"sig_y": 1e308}, "sig_cr10"),
])
def test_unrepresentable_or_nonpositive_curve_values_are_refused(monkeypatch, changes, field):
    with pytest.raises(ValueError, match=field):
        run(monkeypatch, **changes)
