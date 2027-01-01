"""CPT corrections, module report revision E (#7103): correct_cpt by hand.

G22 pp. 18, 31-32 (as the module docstring cites): qt = qc + u2 (1 - a);
qn = qt - sigma_v; Rf = 100 fs / qt; Bq = (u2 - u0) / qn. Synthetic inputs.
"""

import math

import pytest

from digitalmodel.geotechnical.cpt import CPTData, EVALUATED, NOT_EVALUATED, correct_cpt


def _rows():
    data = CPTData([5.0, 10.0, 15.0], [1000.0, 2000.0, 3000.0], [20.0, 30.0, 40.0],
                   area_ratio=0.8, pressure_unit="kPa", u2=[200.0, 300.0, None])
    return correct_cpt(data, total_stress_pa=[90e3, 180e3, 270e3],
                       equilibrium_pore_pressure_pa=[50e3, 100e3, 150e3])


def test_hand_values_rows_with_u2():
    first, second, _ = _rows()
    # Row 1: qt = 1000 + 200 x 0.2 = 1040 kPa; qn = 950 kPa; Rf = 2000/1040 %; Bq = 150/950.
    assert first.qt_pa == pytest.approx(1.04e6, rel=1e-12)
    assert first.qn_pa == pytest.approx(9.5e5, rel=1e-12)
    assert first.rf_percent == pytest.approx(100 * 20 / 1040, rel=1e-12)
    assert first.bq == pytest.approx(150 / 950, rel=1e-12)
    assert first.effective_stress_pa == pytest.approx(4.0e4, rel=1e-12)
    assert first.status == EVALUATED
    # Row 2: qt = 2000 + 300 x 0.2 = 2060 kPa; qn = 1880 kPa; Rf = 3000/2060 %; Bq = 200/1880.
    assert second.qt_pa == pytest.approx(2.06e6, rel=1e-12)
    assert second.qn_pa == pytest.approx(1.88e6, rel=1e-12)
    assert second.rf_percent == pytest.approx(100 * 30 / 2060, rel=1e-12)
    assert second.bq == pytest.approx(200 / 1880, rel=1e-12)


def test_missing_u2_stays_unavailable():
    third = _rows()[2]
    assert (third.qt_pa, third.qn_pa, third.rf_percent, third.bq) == (None, None, None, None)
    assert third.status == NOT_EVALUATED
    assert "u2 is missing" in third.reason


def test_f20_infinite_u2_message_names_finite():
    with pytest.raises(ValueError, match=r"^u2 must be finite$"):
        CPTData([1.0], [1.0], [0.01], area_ratio=0.8, pressure_unit="MPa", u2=[math.inf])
