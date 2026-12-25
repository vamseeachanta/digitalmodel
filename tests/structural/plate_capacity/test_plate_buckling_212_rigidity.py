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
    k_2 = 5.34 + 4 / math.sqrt(INPUTS["l1_p"])  # the script's own k_2, not reviewed here
    k_4 = (INPUTS["l3_p"] + 1 / INPUTS["l3_p"]) ** 2
    assert results["t_cr1"] == pytest.approx(k_2 * base(), rel=1e-12)
    assert results["sig_cr7"] == pytest.approx(math.sqrt(3) * k_2 * base(), rel=1e-12)
    assert results["t_cr2"] == pytest.approx(k_2 * base(), rel=1e-12)
    assert results["sig_cr8"] == pytest.approx(
        math.sqrt(3) * INPUTS["k_3"] * base(), rel=1e-12)
    assert results["sig_cr9"] == pytest.approx(math.sqrt(3) * k_4 * base(), rel=1e-12)
