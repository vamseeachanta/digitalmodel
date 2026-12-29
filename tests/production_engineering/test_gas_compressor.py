"""Golden cases for centrifugal and reciprocating compressor stage power (#7837).

Centrifugal corrected fields use the inlet/base Z ratio: inlet z1 as in
Natural Gas Compression Eq. 14.1; the base-z divisor is derived from
conservation of molar flow, not stated by that equation.
The other expected values were computed by evaluating the legacy workbooks' own formulas
on synthetic inputs and are transcribed from issue #7837. They check the port
against the workbook method, not against vendor compressor performance data.
"""

import pytest

from digitalmodel.production_engineering.gas_compressor import (
    centrifugal_stage_power,
    reciprocating_stage_power,
)
from digitalmodel.production_engineering.gas_pvt import pseudo_critical_linear

RTOL = 1e-6
# The issue rounds golden values to 6 decimals; allow half a unit of that rounding.
ATOL = 5e-7

# q_MMscfd, T1_F, p1_psia, sg, p2_psia, k, eff_overall, Tb_F, pb_psia
INPUTS = [
    (24, 80, 150, 0.66, 450, 1.28, 0.82, 60, 14.7),
    (50, 95, 400, 0.72, 1100, 1.27, 0.78, 60, 14.7),
    (10, 60, 80, 0.62, 300, 1.31, 0.84, 60, 14.73),
]

CEN = {
    "q1_inlet_cfm": [1696.153846, 1361.929087, 1278.645833],
    "Ep_first": [0.710113, 0.707159, 0.706309],
    "T2_first_F": [297.479122, 292.268454, 349.703964],
    "z1": [0.973603, 0.924261, 0.985776],
    "z2": [0.979404, 0.943012, 0.991471],
    "q_corrected_cfm": [1656.231308, 1263.116578, 1263.770555],
    "Ep": [0.709793, 0.706145, 0.706152],
    "n_ratio": [0.308189, 0.301069, 0.335114],
    "T2_F": [297.594945, 292.597065, 349.783965],
    "gas_hp": [2004.360225, 3732.319140, 1042.691529],
    "brake_hp": [2054.360225, 3782.319140, 1092.691529],
    "poly_head_lbfft_lbm": [55617.512169, 45311.534404, 73412.585396],
}

REC = {
    "z1": [0.973603, 0.924261, 0.985776],
    "hp_per_MMscfd": [55.685779, 49.124871, 68.048333],
    "brake_hp": [1629.827664, 3149.030173, 810.099204],
    "T2_F": [222.352778, 217.049232, 247.800207],
    "T_avg_F": [151.176389, 156.024616, 153.900103],
    "cp_btu_lbmol_F": [9.751764, 10.640246, 9.219001],
    "heat_btu_day": [43977880.59, 85709835.67, 22853559.93],
}


def _cen(i, **over):
    q, t1, p1, sg, p2, k, _, tb, pb = INPUTS[i]
    args = dict(
        q_mmscfd=q, T1_F=t1, p1_psia=p1, p2_psia=p2, sg=sg, k=k, Tb_F=tb, pb_psia=pb
    )
    args.update(over)
    return centrifugal_stage_power(**args)


def _rec(i, **over):
    q, t1, p1, sg, p2, k, eo, tb, pb = INPUTS[i]
    args = dict(
        q_mmscfd=q,
        T1_F=t1,
        p1_psia=p1,
        p2_psia=p2,
        sg=sg,
        k=k,
        eff_overall=eo,
        Tb_F=tb,
        pb_psia=pb,
    )
    args.update(over)
    return reciprocating_stage_power(**args)


@pytest.mark.parametrize("i", range(3))
@pytest.mark.parametrize("field", sorted(CEN))
def test_centrifugal_golden(i, field):
    assert getattr(_cen(i), field) == pytest.approx(CEN[field][i], rel=RTOL, abs=ATOL)


@pytest.mark.parametrize("i", range(3))
@pytest.mark.parametrize("field", sorted(REC))
def test_reciprocating_golden(i, field):
    assert getattr(_rec(i), field) == pytest.approx(REC[field][i], rel=RTOL, abs=ATOL)


def test_pseudo_critical_linear():
    tpc, ppc = pseudo_critical_linear(0.66)
    assert tpc == pytest.approx(169 + 314 * 0.66, rel=1e-12)
    assert ppc == pytest.approx(708.75 - 57.5 * 0.66, rel=1e-12)


def test_power_rises_with_ratio_and_rate():
    for make in (_cen, _rec):
        low, high = make(0, p2_psia=300), make(0, p2_psia=600)
        assert high.brake_hp > low.brake_hp
        assert make(0, q_mmscfd=30).brake_hp > make(0, q_mmscfd=20).brake_hp


def test_ratio_near_one_gives_no_gas_power():
    cen = _cen(0, p2_psia=150 * (1 + 1e-9))
    assert cen.gas_hp == pytest.approx(0.0, abs=1e-4)
    assert cen.brake_hp == pytest.approx(50.0, abs=1e-4)
    assert _rec(0, p2_psia=150 * (1 + 1e-9)).brake_hp == pytest.approx(0.0, abs=1e-4)


@pytest.mark.parametrize(
    "over, name",
    [
        ({"p2_psia": 150}, "p2_psia"),
        ({"k": 1.0}, "k"),
        ({"q_mmscfd": 0.0}, "q_mmscfd"),
        ({"p1_psia": -1.0}, "p1_psia"),
        ({"sg": 0.0}, "sg"),
    ],
)
def test_invalid_inputs_raise(over, name):
    for make in (_cen, _rec):
        with pytest.raises(ValueError, match=name):
            make(0, **over)


@pytest.mark.parametrize("eff", [0.0, 1.2])
def test_overall_efficiency_out_of_range_raises(eff):
    with pytest.raises(ValueError, match="eff_overall"):
        _rec(0, eff_overall=eff)


def test_cooling_back_to_inlet_uses_full_temperature_drop():
    # Case 1 sensible heat balance, 2640 lbmol/MMscf at 14.7 psia and 520 R.
    result = _rec(0)
    assert result.heat_btu_day == pytest.approx(43977880.59, abs=0.01)
    assert result.cooler_duty_btu_day == pytest.approx(87955761.19, abs=0.01)


@pytest.mark.parametrize("tb, pb", [(32, 14.7), (60, 15.0)])
def test_cooler_duty_at_equal_molar_flow(tb, pb):
    # Ideal gas at base conditions, q * pb / Tb held constant.
    q = 24 * (tb + 460) / 520 * 14.7 / pb
    result = _rec(0, q_mmscfd=q, Tb_F=tb, pb_psia=pb)
    assert result.cooler_duty_btu_day == pytest.approx(87955761.19, abs=0.01)
