"""HT-02 generator: complete case tree and air properties (no solver needed)."""

import importlib.util
from pathlib import Path

import pytest

CASE = Path(__file__).resolve().parents[2] / "docs/domains/cfd/runs/ht-02-hot-water-pipe"


def load():
    spec = importlib.util.spec_from_file_location("ht02_make_case", CASE / "make_case.py")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


@pytest.mark.parametrize("mode, gravity", [("free", "(0 0 -9.81)"), ("forced", "(0 0 0)")])
def test_case_tree(tmp_path, mode, gravity):
    m = load()
    s = m.write(tmp_path, mode, "coarse")
    assert s["cells_around"] == 128
    for r in m.REGIONS:
        for f in (f"system/{r}/blockMeshDict", f"0/{r}/T", f"constant/{r}/thermophysicalProperties"):
            assert (tmp_path / f).is_file(), f
    assert gravity in (tmp_path / "constant/air/g").read_text(encoding="utf-8")
    # incompressiblePerfectGas would make the Sutherland conductivity 26 % too high
    assert "equationOfState perfectGas" in (tmp_path / "constant/air/thermophysicalProperties").read_text(encoding="utf-8")


def test_air_properties_are_those_of_air():
    rho, mu, k = load().air_props(300.0)
    assert rho == pytest.approx(1.16, rel=0.01)
    assert mu == pytest.approx(1.846e-5, rel=0.01)
    assert k == pytest.approx(0.0263, rel=0.03)
