"""Ultimate usage factors of the legacy plateBucklingCal_G to _K scripts (#7844, F2).

Each script works out two ultimate buckling resistances per stress component,
sigma_k / sqrt(1 + lambda**4) and sigma_k / (sqrt(2) lambda), and its own
``if lambda < 1`` test states which one applies. The usage factor must then use
the resistance that test selects. Before the fix every script divided by a
fixed one (``_1`` for x and shear, ``_2`` for y and equivalent), whatever the
slenderness. Expected values are written here from the scripts' stated rule,
not read from script output.

The scripts run at module scope and import a stored input provider by an
absolute name; the test injects its own provider under that name.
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

# Synthetic plates in the scripts' units (ft, ksi). Thin: every slenderness
# is above 1. Thick: every slenderness is below 1.
PLATES = {
    "thin": {"l": 8.0, "s": 2.5, "t": 0.02},
    "thick": {"l": 8.0, "s": 2.5, "t": 0.2},
}


def _inputs(col, plate):
    up = col.upper()
    names = {
        f"l_{up}": plate["l"], f"s_{up}": plate["s"], f"t_{up}": plate["t"],
        f"D_{up}": 40.0,
        f"σ{up}_xx": 10.0, f"σ{up}_yy": 5.0, f"τ_{up}": 3.0,
        f"k4_{up}": 0.26,
        "f_I": 34.0, "E_I": 30450.0, "p_I": 0.3,
        "c_xx": 4.0, "cxx": 7.0, "ϒ_M": 1.15,
        "x7": 101325, "x8": 1025, "x9": 9.81, "x10": 0.000145038, "x11": 0.001,
        "C_τ": 1, "ci_1": 0, "C_τe2": 1,
    }
    # plateBucklingCal_H reads column I's buckling factor k4_I (open finding).
    names.setdefault("k4_I", 0.26)
    # plateBucklingCal_i prints the provider's loading dictionary.
    names[f"plate{up}Loading"] = {"ShearStress": names[f"τ_{up}"]}
    # Python folds identifiers to NFKC (the scripts' ϒ_M is read as Υ_M).
    return {unicodedata.normalize("NFKC", k): v for k, v in names.items()}


def _run(monkeypatch, col, plate):
    package = types.ModuleType("DataProvision")
    provider = types.ModuleType(PROVIDER)
    provider.__dict__.update(_inputs(col, plate))
    monkeypatch.setitem(sys.modules, "DataProvision", package)
    monkeypatch.setitem(sys.modules, PROVIDER, provider)
    return runpy.run_path(str(ROOT / f"plateBucklingCal_{col}.py"))


def _key(name):
    return unicodedata.normalize("NFKC", name)


def _ultimate(sigma_k, lam):
    """The scripts' stated rule: sigma_k/sqrt(1+lambda^4) below 1, else sigma_k/(sqrt 2 lambda)."""
    return sigma_k / math.sqrt(1 + lam**4) if lam < 1 else sigma_k / math.sqrt(2) / lam


@pytest.mark.parametrize("plate", sorted(PLATES))
@pytest.mark.parametrize("col", COLUMNS)
def test_ultimate_usage_uses_the_selected_resistance(monkeypatch, col, plate):
    r = _run(monkeypatch, col, PLATES[plate])
    up = col.upper()
    stress = {"x": r[f"σ{up}_xx"], "y": r[f"σ{up}_yy"], "z": r[f"τ_{up}"], "e": r["σ_e1"]}
    sigma_k = {"x": r["σ_kx"], "y": r["σ_ky"], "z": r["τ_k"], "e": r["σ_e"]}
    lam_name = {"x": "λx", "y": "λy", "z": "λτ", "e": "λe"}
    for case in ("simp", "side"):
        lams = [r[f"{lam_name[k]}_{case}"] for k in "xyze"]
        if plate == "thin":
            assert min(lams) > 1, lams
        else:
            assert max(lams) < 1, lams
        for k in "xyze":
            lam = r[f"{lam_name[k]}_{case}"]
            expected = stress[k] / _ultimate(sigma_k[k], lam)
            assert r[f"ηu{k}_{case}"] == pytest.approx(expected, rel=1e-12), (k, case)


@pytest.mark.parametrize("col", COLUMNS)
def test_serviceability_y_usage_has_its_name(monkeypatch, col):
    r = _run(monkeypatch, col, PLATES["thick"])
    up = col.upper()
    expected = r[f"σ{up}_yy"] / (r["σ_ky"] / math.sqrt(1 + r["λy_simp"] ** 4))
    assert r["ηsy_simp"] == pytest.approx(expected, rel=1e-12)
