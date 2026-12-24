"""DNV-OS-E301 (October 2010) line strength on the mooring-strength reference case.

Reference case of row 16 of code variation report CV-2026-001 r2: one permanent line.
Intact: maximum 3,000 kN, 1,500 kN mean and 1,500 kN dynamic. Damaged: 3,600 kN,
1,900 kN mean. Capacity 0.95 MBS (C203).

Hand calculation of the required MBS:
    ULS CC1 dynamic: 1.3 x 3000 / 0.95 = 4105 kN (D202: 1500 > 2/3 x 1500;
                     Table D1 gives the same, 1.10 x 1500 + 1.50 x 1500 = 3900)
    ULS CC2 dynamic: (1.40 x 1500 + 2.10 x 1500) / 0.95 = 5526 kN
    ratio 5526 / 4105 = 1.35
The report row gives 4,110 and 5,530 kN (rounded to 10 kN) and 1.35.
"""

import pytest

from digitalmodel.subsea.mooring_analysis.screening import dnv_e301_2010_strength


def _required(limit_state, cc, analysis, mean, dyn):
    return dnv_e301_2010_strength(
        mean_tension_kn=mean, dynamic_tension_kn=dyn, consequence_class=cc,
        limit_state=limit_state, analysis=analysis, mbs_kn=10_000.0,
    ).required_capacity_kn


def test_reference_case_ends():
    low = _required("ULS", 1, "dynamic", 1500.0, 1500.0)
    high = _required("ULS", 2, "dynamic", 1500.0, 1500.0)
    assert low == pytest.approx(1.3 * 3000 / 0.95)
    assert low == pytest.approx((1.10 * 1500 + 1.50 * 1500) / 0.95)
    assert high == pytest.approx((1.40 * 1500 + 2.10 * 1500) / 0.95)
    assert (round(low, -1), round(high, -1)) == (4110, 5530)
    assert high / low == pytest.approx(1.35, abs=0.005)


@pytest.mark.parametrize("limit_state, cc, analysis, mean, dyn, page_kn", [
    ("ULS", 1, "quasi-static", 1500.0, 1500.0, 5370),
    ("ULS", 2, "quasi-static", 1500.0, 1500.0, 7890),
    ("ALS", 1, "dynamic", 1900.0, 1700.0, 3970),
    ("ALS", 2, "dynamic", 1900.0, 1700.0, 4240),
    ("ALS", 1, "quasi-static", 1900.0, 1700.0, 4170),
    ("ALS", 2, "quasi-static", 1900.0, 1700.0, 5120),
])
def test_page_table_2(limit_state, cc, analysis, mean, dyn, page_kn):
    assert round(_required(limit_state, cc, analysis, mean, dyn), -1) == page_kn


def test_d202_applies_only_above_two_thirds():
    # Mean 900 < 2/3 x 2100 = 1400: Table D1 factors, 1.1 x 900 + 1.5 x 2100 = 4140.
    result = dnv_e301_2010_strength(
        mean_tension_kn=900.0, dynamic_tension_kn=2100.0, consequence_class=1,
        limit_state="ULS", analysis="dynamic", characteristic_capacity_kn=4140.0)
    assert result.required_capacity_kn == pytest.approx(4140.0)
    assert "Table D1" in result.basis and result.passes is True  # D201: ">= 0", equality passes (#5703)
    above = dnv_e301_2010_strength(
        mean_tension_kn=2000.0, dynamic_tension_kn=1000.0, consequence_class=1,
        limit_state="ULS", analysis="dynamic", characteristic_capacity_kn=5000.0)
    assert above.required_capacity_kn == pytest.approx(1.3 * 3000.0)
    assert "D202" in above.basis and above.passes is True


def test_mbs_basis_and_utilisation():
    result = dnv_e301_2010_strength(
        mean_tension_kn=1500.0, dynamic_tension_kn=1500.0, consequence_class=2,
        limit_state="ULS", analysis="dynamic", mbs_kn=5000.0)
    assert result.utilization == pytest.approx(5250.0 / (0.95 * 5000.0))
    assert result.passes is False
    assert "2010-10" in result.basis and "0.95 Smbs (C203)" in result.basis


@pytest.mark.parametrize("change, message", [
    ({"consequence_class": 3}, "consequence class"),
    ({"consequence_class": True}, "consequence class"),
    ({"limit_state": "SLS"}, "ULS or ALS"),
    ({"analysis": "frequency"}, "quasi-static or"),
    ({"mbs_kn": None}, "exactly one"),
    ({"characteristic_capacity_kn": 4000.0}, "exactly one"),
    ({"mean_tension_kn": -1.0}, "mean_tension_kn"),
])
def test_inputs_are_explicit(change, message):
    args = {"mean_tension_kn": 1500.0, "dynamic_tension_kn": 1500.0, "consequence_class": 1,
            "limit_state": "ULS", "analysis": "dynamic", "mbs_kn": 5000.0, **change}
    with pytest.raises(ValueError, match=message):
        dnv_e301_2010_strength(**args)
