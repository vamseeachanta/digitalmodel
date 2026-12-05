"""#4277 item 53: stored on-bottom weight vectors against the current API.

Archimedes: submerged weight = (steel + concrete mass - displaced water
mass) * g. Empty pipe, OD 0.3239 m, wall 0.0127 m, steel 7850 kg/m3,
seawater 1025 kg/m3, g = 9.81 m/s2; coated case adds 75 mm of 3040 kg/m3
concrete. The fixture stored 217 and 2074 N/m, which no Archimedes balance
of these inputs gives.
"""

import math
from pathlib import Path

import pytest
import yaml

from digitalmodel.subsea.on_bottom_stability.dnv_rp_f109 import (
    submerged_weight_per_meter,
)
from digitalmodel.subsea.on_bottom_stability.simplified import submerged_weight

VECTORS = (
    Path(__file__).resolve().parents[2]
    / "fixtures/test_vectors/viv_pipeline_subsea/on_bottom_stability.yaml"
)
D, T, TC = 0.3239, 0.0127, 0.075
RHO_S, RHO_C, RHO_W, G = 7850.0, 3040.0, 1025.0, 9.81


def _archimedes(t_coat: float) -> float:
    di, dh = D - 2 * T, D + 2 * t_coat
    steel = math.pi / 4 * (D**2 - di**2) * RHO_S
    coat = math.pi / 4 * (dh**2 - D**2) * RHO_C
    return (steel + coat - math.pi / 4 * dh**2 * RHO_W) * G


@pytest.fixture(scope="module")
def vectors():
    data = yaml.safe_load(VECTORS.read_text(encoding="utf-8"))
    outputs = {row["symbol"]: row for row in data["outputs"]}
    return outputs, data["worked_examples"]


@pytest.mark.parametrize(("symbol", "t_coat"), [("W_s_bare", 0.0), ("W_s_coated", TC)])
def test_weight_vectors_match_archimedes_and_api(vectors, symbol, t_coat):
    outputs, _ = vectors
    row = outputs[symbol]
    expected = _archimedes(t_coat)
    assert row["test_expected"] == pytest.approx(expected, abs=row["tolerance"])
    rho_c = RHO_C if t_coat else 0.0
    api = submerged_weight(D, T, t_coat, RHO_S, rho_c, 0.0, RHO_W).ws_n_per_m
    f109 = submerged_weight_per_meter(D, T, RHO_S, rho_c, t_coat, 0.0, RHO_W)
    assert api == pytest.approx(row["test_expected"], abs=row["tolerance"])
    assert f109 == pytest.approx(row["test_expected"], abs=row["tolerance"])


def test_hand_values(vectors):
    """127.640 and 1985.526 N/m to three decimals; G_s = 127.640/1054.909."""
    assert _archimedes(0.0) == pytest.approx(127.640, abs=5e-4)
    assert _archimedes(TC) == pytest.approx(1985.526, abs=5e-4)
    outputs, _ = vectors
    gs = _archimedes(0.0) / (RHO_W * G * D**2)
    assert outputs["G_s"]["test_expected"] == pytest.approx(gs, abs=outputs["G_s"]["tolerance"])


def test_coated_worked_example_uses_corrected_weight(vectors):
    """SF = mu (W_s - F_L) / F_D at D_hydro = 0.4739 m, U = 1.5 m/s.

    F_L = 0.5*0.9*1025*0.4739*2.25 = 491.819 N/m;
    F_D = 0.5*0.7*1025*0.4739*2.25 = 382.526 N/m;
    SF = 0.5*(1985.526 - 491.819)/382.526 = 1.952.
    """
    _, examples = vectors
    coated = next(e for e in examples if e["inputs"].get("t_concrete"))
    dh = D + 2 * TC
    f_l = 0.5 * 0.9 * RHO_W * dh * 1.5**2
    f_d = 0.5 * 0.7 * RHO_W * dh * 1.5**2
    assert coated["outputs"]["W_s"] == pytest.approx(_archimedes(TC), abs=0.001)
    sf = 0.5 * (_archimedes(TC) - f_l) / f_d
    assert coated["outputs"]["stability_factor"] == pytest.approx(sf, abs=0.001)
