"""Each legacy plateBucklingCal script reads its own column's material (#7844).

``parameters_Col_All`` holds a yield strength, Young's modulus, Poisson's ratio
and buckling factor ``k4`` for each workbook column G to K. Before the fix the
G, H, J and K scripts read column I's ``f_I``, ``E_I`` and ``p_I``, and the H
script also read ``k4_I``: a plate in column G with a different steel got
column I's results. The stored columns share one material, so stored results
do not move; the test gives column I a different steel to tell them apart.
"""
import math
from pathlib import Path
import runpy
import sys
import types
import unicodedata

import pytest

ROOT = Path(__file__).resolve().parents[3] / "src/digitalmodel/structural/plate_capacity"
PROVIDER = "DataProvision.parameters_Col_All"
COLUMNS = ["G", "H", "i", "J", "K"]

OWN = {"f": 50.0, "E": 29000.0, "p": 0.28, "k4": 0.21}
OTHER = {"f": 34.0, "E": 30450.0, "p": 0.30, "k4": 0.15}


def _inputs(col):
    up = col.upper()
    names = {
        f"l_{up}": 8.0, f"s_{up}": 2.5, f"t_{up}": 0.05, f"D_{up}": 40.0,
        f"σ{up}_xx": 10.0, f"σ{up}_yy": 5.0, f"τ_{up}": 3.0,
        "c_xx": 4.0, "cxx": 7.0, "ϒ_M": 1.15,
        "x7": 101325, "x8": 1025, "x9": 9.81, "x10": 0.000145038, "x11": 0.001,
        "C_τ": 1, "ci_1": 0, "C_τe2": 1,
    }
    for other in "GHIJK":
        values = OWN if other == up else OTHER
        for key, value in values.items():
            names[f"{key}_{other}"] = value
    names[f"plate{up}Loading"] = {"ShearStress": names[f"τ_{up}"]}
    return {unicodedata.normalize("NFKC", k): v for k, v in names.items()}


def _run(monkeypatch, col):
    package = types.ModuleType("DataProvision")
    provider = types.ModuleType(PROVIDER)
    provider.__dict__.update(_inputs(col))
    monkeypatch.setitem(sys.modules, "DataProvision", package)
    monkeypatch.setitem(sys.modules, PROVIDER, provider)
    return runpy.run_path(str(ROOT / f"plateBucklingCal_{col}.py"))


@pytest.mark.parametrize("col", COLUMNS)
def test_script_uses_its_own_column_material(monkeypatch, col):
    r = _run(monkeypatch, col)
    up = col.upper()
    f, e, p, k4 = OWN["f"], OWN["E"], OWN["p"], OWN["k4"]
    # Characteristic strengths are the column's yield strength.
    assert r["σ_kx"] == f and r["σ_ky"] == f and r["σ_e"] == f
    assert r["τ_k"] == pytest.approx(f / math.sqrt(3), rel=1e-12)
    # Plate flexural factor pi^2 E / 12 / (1 - nu^2) with the column's E and nu.
    assert r["x6"] == pytest.approx(3.14159**2 * e / 12 / (1 - p**2), rel=1e-12)
    # Slenderness of the plate with the column's f and E.
    s_over_t = 2.5 / 0.05
    assert r["λ_p"] == pytest.approx(0.525 * s_over_t * math.sqrt(f / e), rel=1e-12)
    # Transverse resistance uses the column's k4 (the H script read k4_I).
    t_over_l = 0.05 / 8.0
    # At 40 m the pressure exceeds 2 f (t/s)^2. Evaluate the reduction
    # independently so a wrong yield strength in Kp also fails this check.
    pressure = (101325 + 1025 * 40 * 9.81) * 0.000145038 / 1000
    kp = 1 - (0.05 * s_over_t - 0.75) * (pressure / f - 2 / s_over_t**2)
    assert r["Kp"] == pytest.approx(kp, rel=1e-12)
    a = 1.3 * t_over_l * math.sqrt(e / f)
    expected = (a + k4 * (1 - a)) * f * kp
    assert r["σy_R"] == pytest.approx(expected, rel=1e-12), up
