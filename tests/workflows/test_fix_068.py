"""Decision, reference and workflow regressions for the post-merge review."""

import numpy as np
import pytest

from digitalmodel import codes
from digitalmodel._report_signoff import sign_off
from digitalmodel.decision_spine import _classify, _first_crossing
from digitalmodel.engine import _embedded_outputs, engine
from digitalmodel.subsea.pipeline.free_span.wave_velocity import jonswap_spectrum


@pytest.mark.parametrize("gamma", [np.nan, np.inf, True, np.bool_(True)])
def test_invalid_gamma(gamma):
    omega = np.geomspace(.01, 100, 10000)
    # Hs = 2 m implies m0 = Hs²/16 = 0.25 m².
    valid = jonswap_spectrum(omega, 2, 10, gamma=1.)
    integrate = getattr(np, "trapezoid", None) or np.trapz
    assert integrate(valid, omega) == pytest.approx(.25, rel=1e-5)
    with pytest.raises((TypeError, ValueError), match="gamma"):
        jonswap_spectrum(omega, 2, 10, gamma=gamma)


@pytest.mark.parametrize("times", [[0, np.nan], [0, -10], [0, 0], [0]])
def test_crossing_time(times):
    roll = np.array([1., 3.])
    assert _first_crossing(np.array([0, 10]), roll, 2, 0) == 10
    with pytest.raises(ValueError, match="time"):
        _first_crossing(np.array(times), roll, 2, 0)


@pytest.mark.parametrize("caution,limit", [(3, 2), (1.5, np.inf), (0, 2)])
def test_ordered_limits(caution, limit):
    with pytest.raises(ValueError, match="caution|limit"):
        _classify(1, caution, limit)


def test_current_approval():
    metadata = {"revision": "01", "revision_history": [{"rev": "01 ", "approved": "Approved"}]}
    with pytest.raises(ValueError, match="Independent check"):
        sign_off(metadata, [])


# Publication records linked in docs/domains/codes-register.md.
@pytest.mark.parametrize("ref,label", [
    (codes.API_RP_2RD, "API RP 2RD (1998)"),
    (codes.DNV_ST_F201, "DNV-ST-F201 (January 2020, amended October 2021)"),
    (codes.API_5L, "API 5L (2018) / ISO 3183 (2019)"),
    (codes.API_11B, "API 11B"),
])
def test_public_editions(ref, label):
    assert ref.label == label
    assert codes.API_STD_2RD.label == "API STD 2RD (2013)"


def test_rebased_collision(tmp_path):
    paths = {"summary_json": "summary/results.dat", "line_tensions_csv": "tensions/results.dat"}
    cfg = {"output": paths.copy(), "Analysis": {"result_folder": str(tmp_path)}}
    with pytest.raises(ValueError, match="output"):
        _embedded_outputs(cfg, "fpso_mooring_full")
    assert cfg["output"] == paths


@pytest.mark.parametrize("shape", ["square", None, False, 0, np.nan, ""])
def test_unknown_shape(shape):
    with pytest.raises(ValueError, match="shape"):
        engine(cfg={"basename": "code_dnvrph103", "inputs": {"shape": shape}}, config_flag=False)


@pytest.mark.parametrize("cfg", [{"basename": None}, {"basename": " "}, {"meta": None}, {"meta": {}}])
def test_blank_workflow(cfg):
    with pytest.raises(ValueError, match="basename"):
        engine(cfg=cfg, config_flag=False)
