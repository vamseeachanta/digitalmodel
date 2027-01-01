"""casing_design takes a real-gas column in place of the constant gradient (#7827)."""
import pytest

from digitalmodel.well.gas_column import shut_in_wellhead_pressure
from digitalmodel.well.tubulars.casing_design import (
    DEFAULT_GAS_GRADIENT_PSI_FT,
    gas_column_gradient_psi_ft,
    shut_in_tubing_pressure,
)

# Issue #7827 golden case 1 (synthetic, sweet lean gas), mol %.
CASE1 = dict(N2=1, C1=90, CO2=2, C2=4, H2S=0, C3=2, iC4=0.5, nC4=0.5, iC5=0, nC5=0, C6=0)
P_BH, TVD, T_BH, T_S = 10000.0, 15000.0, 250.0, 60.0
WHP_GOLDEN = 8049.4289  # psia, issue #7827 table


def test_gradient_gives_the_gas_column_wellhead_pressure():
    g = gas_column_gradient_psi_ft(P_BH, TVD, T_BH, T_S, CASE1)
    sitp = shut_in_tubing_pressure(P_BH, TVD, g)
    whp = shut_in_wellhead_pressure(P_BH, T_BH, T_S, TVD, CASE1)
    assert sitp == pytest.approx(whp, rel=1e-12)
    # gas_column documents a 1.7e-5 worst-case residual on the golden WHP.
    assert sitp == pytest.approx(WHP_GOLDEN, rel=2e-5)


def test_average_gradient_against_the_constant():
    g = gas_column_gradient_psi_ft(P_BH, TVD, T_BH, T_S, CASE1)
    assert g == pytest.approx((P_BH - WHP_GOLDEN) / TVD, rel=2e-4)
    # Recorded difference, no assertion on its size: about +0.030 psi/ft,
    # so the constant gives a SITP about 451 psi higher for this case.
    assert g - DEFAULT_GAS_GRADIENT_PSI_FT == pytest.approx(0.030038, abs=1e-4)


def test_zero_depth_is_refused():
    with pytest.raises(ValueError):
        gas_column_gradient_psi_ft(P_BH, 0.0, T_BH, T_S, CASE1)


def test_half_step_column_retains_pressure_drop():
    # Independent RK4 integration of rho/144 gives 489.6104 psia at surface.
    g = gas_column_gradient_psi_ft(500, 1000, 80, 60, {"C1": 1}, step_ft=2000)
    assert g == pytest.approx((500 - 489.6104) / 1000, rel=1e-3)
