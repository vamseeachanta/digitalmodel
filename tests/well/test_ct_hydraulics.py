"""Synthetic closed circulation loop, Newtonian fluid and concentric annulus."""

import numpy as np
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


def test_default_measured_depth_uses_tubing_length(loop):
    loop["well"]["measured_depth_m"] = np.int32(0)
    loop["ct"]["length_m"] = np.int32(1000)
    loop["annulus"] = {"length_m": None}  # Base configuration inherits the depth.
    result = CTHydraulics().calculate(loop)
    # Darcy-Weisbach return loss plus 0.052 * 10 * 1000 / 0.3048 psi.
    assert result["annulus"]["pressure_loss_psi"] == 190.5
    assert result["summary"]["downhole_pressure_psi"] == 1896.5


@pytest.mark.parametrize("section,key,length", [
    ("annulus", "length_m", 0), ("annulus", "length_m", 999),
    ("well", "measured_depth_m", np.int32(999)), ("ct", "length_m", 0),
])
def test_circulation_requires_return_path_to_reach_tvd(loop, section, key, length):
    loop.setdefault(section, {})[key] = length
    with pytest.raises(ValueError, match="annulus.length_m"):
        CTHydraulics().calculate(loop)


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


@pytest.mark.parametrize("section,key", [("ct", "od_in"), ("fluid", "density_ppg")])
def test_missing_circulation_input(loop, section, key):
    del loop[section][key]
    with pytest.raises(ValueError, match=key):
        CTHydraulics().calculate(loop)


@pytest.mark.parametrize("section,key,value", [
    ("ct", "od_in", 0), ("ct", "od_in", 1.5), ("ct", "od_in", 1),
    ("annulus", "inner_od_in", 0), ("annulus", "inner_od_in", 1.5),
    ("annulus", "inner_od_in", 1), ("fluid", "density_ppg", 0),
    ("fluid", "density_ppg", -1), ("ct", "wall_thickness_in", 1),
])
def test_invalid_circulation_geometry_or_density(loop, section, key, value):
    if key == "wall_thickness_in":
        del loop["ct"]["id_in"]
    loop.setdefault(section, {})[key] = value
    with pytest.raises(ValueError, match="od_in|id_in|density_ppg"):
        CTHydraulics().calculate(loop)


@pytest.mark.parametrize("bad", [True, np.bool_(True), np.ma.masked, np.nan, np.inf,
                                 np.timedelta64(2, "D"), np.datetime64("2026"), 2j, "2", "bad"])
def test_circulation_requires_real_measurements(loop, bad):
    for section, keys in {
        "flow": ("rate_gpm",),
        "fluid": ("density_ppg", "viscosity_cp", "ct_viscosity_cp", "annulus_viscosity_cp"),
        "well": ("tvd_m", "measured_depth_m", "hole_id_in", "wellhead_pressure_psi"),
        "ct": ("od_in", "id_in", "length_m", "roughness_in", "reel_pressure_drop_psi",
               "wall_thickness_in", "volume_gal"),
        "annulus": ("inner_od_in", "hole_id_in", "length_m", "roughness_in",
                    "hydraulic_diameter_override_in"),
        "bha": ("pressure_drop_psi",),
        "options": ("flow_regime_transition_re",),
    }.items():
        for key in keys:
            config = {**loop, section: {**loop.get(section, {}), key: bad}}
            with pytest.raises((TypeError, ValueError), match=key):
                CTHydraulics().calculate(config)
    del loop["ct"]["id_in"]
    for key in ("wall_thickness_in", "volume_gal"):
        with pytest.raises((TypeError, ValueError), match=key):
            CTHydraulics().calculate({**loop, "ct": {**loop["ct"], key: bad}})


def test_return_override_needs_density(loop):
    del loop["ct"]["od_in"]
    loop["annulus"] = {"inner_od_in": np.int32(2)}
    loop["fluid"]["density_ppg"] = np.int32(10)
    result = CTHydraulics().calculate(loop)
    assert result["annulus"]["pressure_loss_psi"] == 190.5
    assert result["summary"]["downhole_pressure_psi"] == 1896.5
    loop["fluid"]["density_ppg"] = None
    with pytest.raises((TypeError, ValueError), match="density_ppg"):
        CTHydraulics().calculate(loop)
