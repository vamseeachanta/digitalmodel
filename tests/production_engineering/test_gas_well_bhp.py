"""Golden cases for the dry-gas flowing bottom-hole pressure methods (issue #7836).

Golden values are from the issue: the legacy workbooks' own formulas
evaluated with synthetic inputs. The workbook converts degrees with
``theta/57.3``; the golden cases pass ``degrees_per_radian=57.3`` so that
every intermediate is pinned to 1e-6.
"""

import math

import pytest

from digitalmodel.production_engineering.gas_well_bhp import (
    gas_bhp_average_tz,
    gas_bhp_cullender_smith,
)

INPUTS = [
    dict(sg=0.65, d=2.441, e_d=0.0007, L=8000, theta=0, p_hf=1000, T_hf=120, T_wf=180, q=3),
    dict(sg=0.7, d=1.995, e_d=0.0005, L=12000, theta=20, p_hf=1500, T_hf=100, T_wf=240, q=5),
    dict(sg=0.6, d=2.992, e_d=0.0004, L=6000, theta=0, p_hf=500, T_hf=80, T_wf=160, q=1.5),
]
GOLDEN = [
    dict(Ppc=670.90625, Tpc=373.96875, f=0.018028, z_avg=0.888923, s=0.359617,
         atz_pwf=1261.620214, I_hf=384.920529, I_mf=373.036638, I_wf=362.447734,
         z_wf=0.900302, p_mf=1128.635237, cs_pwf=1261.200936),
    dict(Ppc=669.125, Tpc=389.375, f=0.016692, z_avg=0.830473, s=0.565763,
         atz_pwf=2431.823237, I_hf=172.63481, I_mf=170.381618, I_wf=168.696392,
         z_wf=0.884101, p_mf=1959.161681, cs_pwf=2423.656563),
    dict(Ppc=672.5, Tpc=358.5, f=0.015887, z_avg=0.944944, s=0.24632,
         atz_pwf=572.86085, I_hf=915.347691, I_mf=925.313074, I_wf=934.202191,
         z_wf=0.954949, p_mf=536.671613, cs_pwf=572.971396),
]
IDS = ["case1", "case2", "case3"]


def near(value, expected, rel=1e-6):
    # golden values are rounded to 6 decimals
    return value == pytest.approx(expected, rel=rel, abs=6e-7)


@pytest.mark.parametrize("inp,gold", zip(INPUTS, GOLDEN), ids=IDS)
def test_average_tz_golden(inp, gold):
    r = gas_bhp_average_tz(**inp, degrees_per_radian=57.3)
    assert near(r.Ppc_psia, gold["Ppc"]) and near(r.Tpc_R, gold["Tpc"])
    assert near(r.f_moody, gold["f"])
    assert near(r.z_avg, gold["z_avg"]) and near(r.s, gold["s"])
    assert near(r.p_wf_psia, gold["atz_pwf"], rel=1e-5)


@pytest.mark.parametrize("inp,gold", zip(INPUTS, GOLDEN), ids=IDS)
def test_cullender_smith_golden(inp, gold):
    r = gas_bhp_cullender_smith(**inp, degrees_per_radian=57.3)
    assert near(r.I_hf, gold["I_hf"]) and near(r.I_mf, gold["I_mf"])
    assert near(r.I_wf, gold["I_wf"]) and near(r.z_wf, gold["z_wf"])
    assert near(r.p_mf_psia, gold["p_mf"], rel=1e-5)
    assert near(r.p_wf_psia, gold["cs_pwf"], rel=1e-5)


def test_radians_default_keeps_pressures_within_tolerance():
    inp, gold = INPUTS[1], GOLDEN[1]
    assert near(gas_bhp_average_tz(**inp).p_wf_psia, gold["atz_pwf"], rel=1e-5)
    assert near(gas_bhp_cullender_smith(**inp).p_wf_psia, gold["cs_pwf"], rel=1e-5)


@pytest.mark.parametrize("inp", INPUTS, ids=IDS)
def test_zero_rate_is_static_column(inp):
    zero = dict(inp, q=0.0)
    atz = gas_bhp_average_tz(**zero)
    assert atz.p_wf_psia == pytest.approx(inp["p_hf"] * math.exp(atz.s / 2), rel=1e-9)
    cs = gas_bhp_cullender_smith(**zero)
    assert cs.p_wf_psia > inp["p_hf"] and atz.p_wf_psia > inp["p_hf"]
    assert cs.p_wf_psia == pytest.approx(atz.p_wf_psia, rel=5e-3)


@pytest.mark.parametrize("inp", INPUTS, ids=IDS)
def test_flowing_exceeds_wellhead(inp):
    assert gas_bhp_average_tz(**inp).p_wf_psia > inp["p_hf"]
    assert gas_bhp_cullender_smith(**inp).p_wf_psia > inp["p_hf"]


@pytest.mark.parametrize(
    "bad",
    [dict(d=0), dict(L=-1), dict(p_hf=0), dict(q=-1), dict(theta=90), dict(theta=-95),
     dict(sg=math.nan), dict(T_hf=-300, T_wf=-300)],
)
def test_invalid_inputs(bad):
    inp = dict(INPUTS[0], **bad)
    for fn in (gas_bhp_average_tz, gas_bhp_cullender_smith):
        with pytest.raises(ValueError):
            fn(**inp)
