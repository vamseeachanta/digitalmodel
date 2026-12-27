"""Synthetic closed circulation loop, Newtonian fluid and concentric annulus."""

import pytest

from digitalmodel.marine_ops.ct_hydraulics.ct_hydraulics import CTHydraulics


@pytest.fixture
def loop():
    return dict(well=dict(tvd_m=1000, hole_id_in=3), ct=dict(od_in=2, id_in=1.5, length_m=1000),
                flow=dict(rate_gpm=60), fluid=dict(density_ppg=10, viscosity_cp=2),
                bha=dict(pressure_drop_psi=100))


def test_return_path_pressure(loop):
    result = CTHydraulics().calculate(loop)
    assert result["summary"]["downhole_pressure_psi"] == pytest.approx(1706 + 190.5)


def test_laminar_annulus(loop):
    # Concentric Poiseuille solution with R=.0381 m, r=.0254 m, Q=.00378541 m³/s.
    loop["fluid"]["annulus_viscosity_cp"] = 50
    result = CTHydraulics().calculate(loop)
    assert result["annulus"]["pressure_loss_psi"] == pytest.approx(803.95, abs=.051)
    assert result["summary"]["equivalent_circulating_density_ppg"] == pytest.approx(14.712)


def test_null_override(loop):
    loop["fluid"]["ct_viscosity_cp"] = None
    assert CTHydraulics().calculate(loop)["summary"]["pump_pressure_psi"] == 475.3 + 190.5 + 100


@pytest.mark.parametrize("key,value", [("ct_viscosity_cp", 0), ("annulus_viscosity_cp", float("nan"))])
def test_flow_needs_viscosity(loop, key, value):
    loop["fluid"][key] = value
    with pytest.raises(ValueError, match="viscosity"):
        CTHydraulics().calculate(loop)


def test_blocked_flow(loop):
    loop["well"]["hole_id_in"] = 2
    with pytest.raises(ValueError, match="hole"):
        CTHydraulics().calculate(loop)
