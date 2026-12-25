# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Plate-rigidity grouping of the legacy PlateBuckling_212 script (#7844, F2).

The script evaluates elastic plate buckling stresses of the form
k pi^2 E / (12 (1 - nu^2)) (t/b)^2. Expected values are hand formulas written
here, not script output. The script's own steel constant 2.710e7 psi is
pi^2 E / (12 (1 - nu^2)) for E = 30e6 psi and nu = 0.3, so it is a second,
internal comparator of the same grouping.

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
    "l1_p": 104.4, "b_p": 27.6, "t_p": 0.552, "v": 0.3,
    "E": 30.0e6, "E_t": 25.0e6, "sig_y": 33000.0,
    "sig_1": 33000.0, "sig_2": 12280.0,
    "k_1": 0.425, "k_3": 4.0, "k_5": 0.425,
    "lam_2": 1.0, "l2_p": 1.0, "l3_p": 0.8, "x2": 40.0,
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


def test_edge_compression_divides_by_one_minus_nu_squared(results):
    # 0.425 x 9.869588 x 30e6 / 10.92 x (0.552/27.6)^2 = 4609.4 psi
    expected = INPUTS["k_1"] * base()
    assert expected == pytest.approx(4609.42, rel=1e-5)
    assert results["sig_cr1"] == pytest.approx(expected, rel=1e-12)


def test_tangent_modulus_variants(results):
    lam = INPUTS["E_t"] / INPUTS["E"]
    assert results["sig_cr2"] == pytest.approx(INPUTS["k_1"] * lam * base(), rel=1e-12)
    assert results["sig_cr3"] == pytest.approx(
        INPUTS["k_1"] * math.sqrt(lam) * base(), rel=1e-12)


def test_rigidity_matches_the_script_steel_constant(results):
    # sig_cr4 uses 2.710e7 psi for pi^2 E/(12(1 - nu^2)); 27.114e6 rounds to it.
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
    # 27.6/104.4 = 0.264368, squared 0.069891; k = 5.34 + 0.279561 = 5.619561.
    # The old 5.34 + 4/sqrt(104.4) gave 5.731480 (the root of a length in inches).
    assert results["k_2"] == pytest.approx(5.619561, abs=5e-7)
    assert results["t_cr1"] == pytest.approx(60948.08, rel=1e-6)


def test_shear_coefficient_does_not_depend_on_the_length_unit(monkeypatch):
    inches = run(monkeypatch)["k_2"]
    mm = run(monkeypatch, l1_p=104.4 * 25.4, b_p=27.6 * 25.4, t_p=0.552 * 25.4)
    assert mm["k_2"] == pytest.approx(inches, rel=1e-12)


def test_short_panel_branch(monkeypatch):
    # l < b: k = 4 + 5.34 (b/l)^2, stress still on (t/b)^2.
    out = run(monkeypatch, l1_p=13.8)
    assert out["k_2"] == pytest.approx(4 + 5.34 * 2.0**2, rel=1e-12)  # 25.36


@pytest.mark.parametrize("length", [27.6, 0.1 * 276, np.float64(27.6), np.int32(28)])
def test_square_panel_edge(monkeypatch, length):
    # On l = b both branches give 9.34; built from decimal steps and NumPy types.
    b_p = 28 if isinstance(length, np.int32) else 27.6
    out = run(monkeypatch, l1_p=length, b_p=b_p)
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
